;;; vulpea-db-sync-test.el --- Tests for vulpea-db-sync -*- lexical-binding: t; -*-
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
;; Tests for vulpea-db-sync.el
;;
;;; Code:

(require 'ert)
(require 'vulpea-db)
(require 'vulpea-db-query)
(require 'vulpea-db-sync)
(require 'vulpea-test-helpers)

;;; Queue Tests

(ert-deftest vulpea-db-sync-enqueue-basic ()
  "Test basic file queueing."
  (let ((vulpea-db-sync--queue nil)
        (vulpea-db-sync--timer nil)
        (path "/tmp/test.org"))
    (vulpea-db-sync--enqueue path)

    (should (= (length vulpea-db-sync--queue) 1))
    (should (equal (caar vulpea-db-sync--queue) path))
    (should (numberp (cdar vulpea-db-sync--queue)))
    (should vulpea-db-sync--timer)))

(ert-deftest vulpea-db-sync-enqueue-deduplication ()
  "Test queue deduplicates same file."
  (let ((vulpea-db-sync--queue nil)
        (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
        (vulpea-db-sync--timer nil)
        (path "/tmp/test.org"))
    (vulpea-db-sync--enqueue path)
    ;; Use a distinct string object with the same contents
    (vulpea-db-sync--enqueue (concat path ""))

    (should (= (length vulpea-db-sync--queue) 1))))

(ert-deftest vulpea-db-sync-enqueue-multiple-files ()
  "Test queueing multiple files."
  (let ((vulpea-db-sync--queue nil)
        (vulpea-db-sync--timer nil))
    (vulpea-db-sync--enqueue "/tmp/file1.org")
    (vulpea-db-sync--enqueue "/tmp/file2.org")
    (vulpea-db-sync--enqueue "/tmp/file3.org")

    (should (= (length vulpea-db-sync--queue) 3))))

;;; Processing Tests

(ert-deftest vulpea-db-sync-process-queue-basic ()
  "Test basic queue processing."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test\n"))
           (vulpea-db-sync--queue (list (cons path (float-time))))
           (vulpea-db-sync--processing nil)
           ;; The synchronous path; the worker path is covered in
           ;; vulpea-db-worker-test.el.
           (vulpea-db-async-extraction nil))
      (unwind-protect
          (progn
            (vulpea-db-sync--process-queue)

            ;; Verify queue is empty
            (should (null vulpea-db-sync--queue))

            ;; Verify note in database
            (let ((row (car (emacsql (vulpea-db)
                                     [:select [id title] :from notes
                                      :where (= id $s1)]
                                     "test-id"))))
              (should (equal (elt row 0) "test-id"))
              (should (equal (elt row 1) "Test"))))
        (delete-file path)))))

(ert-deftest vulpea-db-sync-cleanup-deleted-files-forgets-rows ()
  "Cleaning up a deleted file drops its change-detection row too.

Leaving that row behind makes a file restored at the same path compare
unchanged, so it is never indexed again."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: cleanup-id\n:END:\n#+TITLE: Cleanup\n")))
      (vulpea-db-update-file path)
      (should (vulpea-db--get-file-hash path))
      (delete-file path)
      (should (= 1 (vulpea-db-sync--cleanup-deleted-files)))
      (should-not (vulpea-db-get-by-id "cleanup-id"))
      (should-not (vulpea-db--get-file-hash path)))))

(ert-deftest vulpea-db-sync-cleanup-deleted-files-using-forgets-rows ()
  "The listed-files variant forgets the rows of anything not listed."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: cleanup-using-id\n:END:\n#+TITLE: U\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            ;; The scan came back without this file, so it is gone as far
            ;; as the database is concerned.
            (should (= 1 (vulpea-db-sync--cleanup-deleted-files-using nil)))
            (should-not (vulpea-db-get-by-id "cleanup-using-id"))
            (should-not (vulpea-db--get-file-hash path)))
        (when (file-exists-p path) (delete-file path))))))

(ert-deftest vulpea-db-sync-updated-hook-fires-on-removed-file ()
  "Removing a tracked file announces on `vulpea-db-updated-functions'.
One call with (PATH 0), after the delete transaction commits, so a
handler querying the database sees the notes gone."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: removed-hook-id\n:END:\n#+TITLE: R\n"))
          calls
          (seen 'unqueried))
      (vulpea-db-update-file path)
      (delete-file path)
      (let ((vulpea-db-updated-functions
             (list (lambda (p count)
                     (push (list p count) calls)
                     (setq seen (vulpea-db-get-by-id "removed-hook-id"))))))
        (vulpea-db-sync--handle-removed-file path))
      (should (equal calls
                     (list (list (vulpea-db-normalize-path path) 0))))
      (should-not seen))))

(ert-deftest vulpea-db-sync-updated-hook-fires-per-file-on-removed-directory ()
  "Removing a directory announces once per tracked file under it.
No call is made for the directory itself."
  (vulpea-test--with-temp-db
    (let* ((dir "/tmp/vulpea-updated-hook-dir")
           (file1 (concat dir "/note1.org"))
           (file2 (concat dir "/subdir/note2.org"))
           calls)
      (vulpea-db)
      (emacsql (vulpea-db)
               [:insert :into files :values $v1]
               (vector file1 "hash1" 12345 100))
      (emacsql (vulpea-db)
               [:insert :into files :values $v1]
               (vector file2 "hash2" 12346 100))
      (let ((vulpea-db-updated-functions
             (list (lambda (p count) (push (list p count) calls)))))
        (vulpea-db-sync--handle-removed-file dir))
      (should (equal (sort calls (lambda (a b) (string< (car a) (car b))))
                     (list (list file1 0) (list file2 0)))))))

(ert-deftest vulpea-db-sync-updated-hook-silent-on-untracked-removal ()
  "Removing a file the database never tracked announces nothing."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let (calls)
      (let ((vulpea-db-updated-functions
             (list (lambda (p count) (push (list p count) calls)))))
        (vulpea-db-sync--handle-removed-file
         "/tmp/vulpea-never-indexed-note.org"))
      (should-not calls))))

(ert-deftest vulpea-db-sync-updated-hook-fires-on-cleanup-deleted ()
  "The deleted-files cleanup announces each file it forgets."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: cleanup-hook-id\n:END:\n#+TITLE: C\n"))
          calls)
      (vulpea-db-update-file path)
      (delete-file path)
      (let ((vulpea-db-updated-functions
             (list (lambda (p count) (push (list p count) calls)))))
        (should (= 1 (vulpea-db-sync--cleanup-deleted-files))))
      (should (equal calls
                     (list (list (vulpea-db-normalize-path path) 0)))))))

(ert-deftest vulpea-db-sync-process-queue-refreshes-worker-settings ()
  "Each batch checks the worker's settings before dispatching to it."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: refresh-id\n:END:\n#+TITLE: R\n"))
           (vulpea-db-sync--queue (list (cons path (float-time))))
           (vulpea-db-sync--processing nil)
           (vulpea-db-async-extraction t)
           (checks 0))
      (unwind-protect
          (cl-letf (((symbol-function 'vulpea-db-worker-refresh-if-changed)
                     (lambda () (setq checks (1+ checks))))
                    ((symbol-function 'vulpea-db-worker-request)
                     (lambda (&rest _))))
            (vulpea-db-sync--process-queue)
            (should (= checks 1)))
        (delete-file path)))))

(ert-deftest vulpea-db-sync-process-queue-groups-worker-requests ()
  "A batch's worker requests go out as one group, flushed once.
In full-write mode the worker then writes the batch in a few
transactions instead of one per file."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-group-" t))
           (paths (vulpea-db-sync-test--make-org-files dir 3))
           (vulpea-db-sync--queue (mapcar (lambda (p) (cons p (float-time)))
                                          paths))
           (vulpea-db-sync--queue-tail (last vulpea-db-sync--queue))
           (vulpea-db-sync--processing nil)
           (vulpea-db-sync-verbose nil)
           (vulpea-db-async-extraction 'full)
           (events nil))
      (unwind-protect
          (cl-letf (((symbol-function 'vulpea-db-worker-refresh-if-changed)
                     #'ignore)
                    ((symbol-function 'vulpea-db-worker-free-slots)
                     (lambda () 100))
                    ((symbol-function 'vulpea-db-worker-should-handle-p)
                     (lambda (_) t))
                    ((symbol-function 'vulpea-db-worker-request)
                     (lambda (&rest _)
                       (push (if vulpea-db-worker--grouping 'grouped 'alone)
                             events)
                       (setq vulpea-db-worker--flush-owed t)))
                    ((symbol-function 'vulpea-db-worker--send-flush)
                     (lambda () (push 'flush events))))
            (vulpea-db-sync--process-queue)
            (should (equal (nreverse events)
                           '(grouped grouped grouped flush))))
        (delete-directory dir t)))))

(ert-deftest vulpea-db-sync-process-queue-requeues-batch-on-lock ()
  "A batch that finds the database locked goes back to the queue.
Its files are taken off the queue before the write transaction
starts; when the transaction cannot get the lock within the busy
timeout (another Emacs, or the full-write worker committing a large
file), they must come back rather than be dropped."
  (vulpea-test--with-temp-db
    (let* ((db (vulpea-db))
           (paths (mapcar (lambda (i)
                            (vulpea-test--create-temp-org-file
                             (format ":PROPERTIES:\n:ID: lock-batch-%d\n:END:\n#+TITLE: L%d\n" i i)))
                          '(1 2)))
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test #'equal))
           (vulpea-db-sync--processing nil)
           (other (sqlite-open vulpea-db-location)))
      (unwind-protect
          (progn
            (sqlite-pragma (oref db handle) "busy_timeout=100")
            (sqlite-execute other "BEGIN IMMEDIATE")
            (dolist (path paths) (vulpea-db-sync--enqueue path))
            (let ((inhibit-message t))
              (vulpea-db-sync--process-queue))
            (should (= 2 (length vulpea-db-sync--queue)))
            (should-not (vulpea-db-get-by-id "lock-batch-1"))
            (sqlite-execute other "ROLLBACK")
            (let ((inhibit-message t))
              (vulpea-db-sync--process-queue))
            (should (vulpea-db-get-by-id "lock-batch-1"))
            (should (vulpea-db-get-by-id "lock-batch-2")))
        (ignore-errors (sqlite-execute other "ROLLBACK"))
        (sqlite-close other)
        (mapc #'delete-file paths)))))

(ert-deftest vulpea-db-sync-process-queue-batch-limit ()
  "Test queue respects batch size limit."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db-sync-batch-size 2)
          (vulpea-db-sync--queue nil)
          (vulpea-db-sync--processing nil)
          (vulpea-db-async-extraction nil)
          (files nil))
      (unwind-protect
          (progn
            ;; Create 3 files
            (dotimes (i 3)
              (let ((path (vulpea-test--create-temp-org-file
                           (format ":PROPERTIES:\n:ID: test-%d\n:END:\n#+TITLE: Test %d\n" i i))))
                (push path files)
                (push (cons path (float-time)) vulpea-db-sync--queue)))

            ;; Process should handle only 2 files
            (vulpea-db-sync--process-queue)

            ;; 1 file should remain in queue
            (should (= (length vulpea-db-sync--queue) 1))

            ;; 2 files should be in database
            (let ((count (caar (emacsql (vulpea-db)
                                        [:select (funcall count *) :from notes]))))
              (should (= count 2))))

        (dolist (file files)
          (when (file-exists-p file)
            (delete-file file)))))))

(ert-deftest vulpea-db-sync-process-queue-skips-missing ()
  "Test processing skips non-existent files."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db-sync--queue (list (cons "/nonexistent.org" (float-time))))
          (vulpea-db-sync--processing nil))
      (vulpea-db-sync--process-queue)

      ;; Should not error, queue should be empty
      (should (null vulpea-db-sync--queue))

      ;; Database should be empty
      (let ((count (caar (emacsql (vulpea-db)
                                  [:select (funcall count *) :from notes]))))
        (should (= count 0))))))

;;; Update Detection Tests

(ert-deftest vulpea-db-sync-update-if-changed-new-file ()
  "Test updating new file that's not in database."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: new-id\n:END:\n#+TITLE: New File\n")))
      (unwind-protect
          (progn
            (vulpea-db-sync--update-file-if-changed path)

            ;; Should be in database
            (should (emacsql (vulpea-db)
                             [:select * :from notes :where (= id $s1)]
                             "new-id")))
        (delete-file path)))))

(ert-deftest vulpea-db-sync-update-if-changed-unchanged-file ()
  "Test skipping file that hasn't changed."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test\n")))
      (unwind-protect
          (progn
            ;; First update
            (vulpea-db-update-file path)

            ;; Get modification count
            (let ((modified-at-1 (caar (emacsql (vulpea-db)
                                                 [:select [modified-at] :from notes
                                                  :where (= id $s1)]
                                                 "test-id"))))
              ;; Second update (no actual changes)
              (sleep-for 0.1)  ; Ensure different timestamp if updated
              (vulpea-db-sync--update-file-if-changed path)

              ;; Should not update (same modified-at)
              (let ((modified-at-2 (caar (emacsql (vulpea-db)
                                                   [:select [modified-at] :from notes
                                                    :where (= id $s1)]
                                                   "test-id"))))
                (should (equal modified-at-1 modified-at-2)))))
        (delete-file path)))))

(ert-deftest vulpea-db-sync-update-if-changed-modified-file ()
  "Test updating file that has changed."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Version 1\n")))
      (unwind-protect
          (progn
            ;; First update
            (vulpea-db-update-file path)

            ;; Modify file
            (sleep-for 0.1)  ; Ensure different mtime
            (with-temp-file path
              (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Version 2\n"))

            ;; Second update should detect change
            (vulpea-db-sync--update-file-if-changed path)

            ;; Verify title updated
            (let ((title (caar (emacsql (vulpea-db)
                                        [:select [title] :from notes
                                         :where (= id $s1)]
                                        "test-id"))))
              (should (equal title "Version 2"))))
        (delete-file path)))))

(ert-deftest vulpea-db-note-modified-at-tracks-file-mtime ()
  "`modified-at' reflects the file's mtime, not the sync wall-clock."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: mtime-id\n:END:\n#+TITLE: Mtime Test\n")))
      (unwind-protect
          ;; Pin the file's modification time to a fixed point in the past,
          ;; clearly distinct from "now" so a sync-clock value would not match.
          (let ((mtime (encode-time (list 0 0 12 1 1 2020 nil -1 nil))))
            (set-file-times path mtime)
            (vulpea-db-update-file path)
            (let ((note (vulpea-db-get-by-id "mtime-id")))
              (should (equal (vulpea-note-modified-at note)
                             (format-time-string "%Y-%m-%d %H:%M:%S" mtime)))))
        (delete-file path)))))

(ert-deftest vulpea-db-sync-update-if-changed-deleted-file ()
  "Test updating file that was deleted after being indexed."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: deleted-id\n:END:\n#+TITLE: To Be Deleted\n")))
      ;; Index the file first
      (vulpea-db-update-file path)

      ;; Verify note exists
      (should (vulpea-db-get-by-id "deleted-id"))

      ;; Delete the file
      (delete-file path)

      ;; Call update-if-changed - should return 'deleted and clean up db
      (let ((result (vulpea-db-sync--update-file-if-changed path)))
        (should (eq result 'deleted)))

      ;; Note should be removed from database
      (should-not (vulpea-db-get-by-id "deleted-id")))))

;;; Scan-on-Enable Tests
;; https://github.com/d12frosted/vulpea/issues/277

(ert-deftest vulpea-db-sync-scan-on-enable-default-background ()
  "Default must be `background' so external changes are picked up on startup."
  (should (eq (eval (car (get 'vulpea-db-sync-scan-on-enable
                              'standard-value)))
              'background)))

(ert-deftest vulpea-db-sync-effective-scan-mode-respects-setting ()
  "Explicit scan mode is used as-is."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (dolist (mode '(background blocking))
      (let ((vulpea-db-sync-scan-on-enable mode))
        (should (eq (vulpea-db-sync--effective-scan-mode) mode))))))

(ert-deftest vulpea-db-sync-effective-scan-mode-accepts-old-async-name ()
  "The old name `async' still means a background scan.
It was renamed because it read like `vulpea-db-async-extraction',
which is about a different thing: which process parses."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db-sync-scan-on-enable 'async))
      (should (eq (vulpea-db-sync--effective-scan-mode) 'background)))))

(ert-deftest vulpea-db-sync-effective-scan-mode-empty-db-fallback ()
  "Empty database forces a background scan even when scanning is disabled."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((vulpea-db-sync-scan-on-enable nil))
      (should (eq (vulpea-db-sync--effective-scan-mode) 'background)))))

(ert-deftest vulpea-db-sync-effective-scan-mode-nil-with-notes ()
  "Explicit nil is honored once the database has content."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-test--insert-test-note "scan-mode-id" "Note")
    (let ((vulpea-db-sync-scan-on-enable nil))
      (should (null (vulpea-db-sync--effective-scan-mode))))))

(ert-deftest vulpea-db-sync-start-scans-when-db-empty ()
  "Activation triggers a scan when the database is empty,
even with `vulpea-db-sync-scan-on-enable' set to nil."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-scan-test-" t))
           (scanned nil)
           (vulpea-db-sync-scan-on-enable nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--idle-timer nil)
           (vulpea-db-sync--watchers nil))
      (cl-letf (((symbol-function 'vulpea-db-sync--scan-files-async)
                 (lambda (dirs _callback) (setq scanned dirs))))
        (unwind-protect
            (progn
              (vulpea-db-sync--start)
              (should (equal scanned (list dir))))
          (vulpea-db-sync--stop)
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-start-no-scan-when-db-has-notes ()
  "Activation honors nil scan mode when the database has content."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-test--insert-test-note "existing-note-id" "Existing")
    (let* ((dir (make-temp-file "vulpea-scan-test-" t))
           (scanned nil)
           (vulpea-db-sync-scan-on-enable nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--idle-timer nil)
           (vulpea-db-sync--watchers nil))
      (cl-letf (((symbol-function 'vulpea-db-sync--scan-files-async)
                 (lambda (dirs _callback) (setq scanned dirs))))
        (unwind-protect
            (progn
              (vulpea-db-sync--start)
              (should (null scanned)))
          (vulpea-db-sync--stop)
          (delete-directory dir t))))))

;;; Org-id Registration Tests

(ert-deftest vulpea-db-sync-register-org-ids-registers-missing ()
  "`vulpea-db-register-org-ids' registers the ids org-id lacks.
Reads ids and paths from the database, no file is opened."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil)
        (vulpea-db-index-heading-level t))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: reg-file\n:END:\n#+TITLE: F\n\n* H\n:PROPERTIES:\n:ID: reg-heading\n:END:\n")))
        (unwind-protect
            (let ((afile (abbreviate-file-name path)))
              (vulpea-db-update-file path)
              ;; A fresh session with nothing saved: empty index.
              (clrhash org-id-locations)
              (setq org-id-files nil)
              (should (= (vulpea-db-register-org-ids) 2))
              (should (equal (gethash "reg-file" org-id-locations) afile))
              (should (equal (gethash "reg-heading" org-id-locations) afile))
              (should (member afile org-id-files)))
          (delete-file path))))))

(ert-deftest vulpea-db-sync-register-org-ids-skips-present ()
  "Ids org-id already has at the right path are not written again.
This is the steady state, and it must cost lookups only."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: reg-present\n:END:\n#+TITLE: F\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (let ((files (copy-sequence org-id-files)))
                (should (= (vulpea-db-register-org-ids) 0))
                (should (equal org-id-files files))))
          (delete-file path))))))

(ert-deftest vulpea-db-sync-register-org-ids-repairs-other-path ()
  "An id org-id knows at another path is pointed at the database's.
The database saw the note move; org-id's saved entry did not."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: reg-moved\n:END:\n#+TITLE: F\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (puthash "reg-moved" "~/elsewhere/old.org" org-id-locations)
              (should (= (vulpea-db-register-org-ids) 1))
              (should (equal (gethash "reg-moved" org-id-locations)
                             (abbreviate-file-name path))))
          (delete-file path))))))

(ert-deftest vulpea-db-sync-register-org-ids-noop-when-tracking-off ()
  "With `org-id-track-globally' nil the registration touches nothing."
  (let ((org-id-track-globally nil)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: reg-off\n:END:\n#+TITLE: F\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file path)
              (should (= (vulpea-db-register-org-ids) 0))
              (should (zerop (hash-table-count org-id-locations))))
          (delete-file path))))))

(defun vulpea-db-sync-test--with-unchanged-indexed-file (scan-mode body)
  "Call BODY with an indexed, unchanged file and an empty org-id index.
SCAN-MODE is bound as `vulpea-db-sync-scan-on-enable'.  BODY takes the
file path.  The async subprocess is replaced by a direct callback.  The
file is skipped by any scan as unchanged, so only the registration of
skipped files can put its id back."
  (let ((org-id-track-globally t)
        (org-id-locations (make-hash-table :test #'equal))
        (org-id-files nil))
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let* ((dir (make-temp-file "vulpea-scan-test-" t))
             (path (expand-file-name "note.org" dir))
             (vulpea-db-sync-scan-on-enable scan-mode)
             (vulpea-db-async-extraction nil)
             (vulpea-db-sync-external-method nil)
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-sync--idle-timer nil)
             (vulpea-db-sync--watchers nil)
             (vulpea-db-sync--queue nil)
             (vulpea-db-sync--queue-tail nil)
             (vulpea-db-sync--queue-set (make-hash-table :test #'equal))
             (vulpea-db-sync--processed-total 0)
             ;; A migration flag left by an earlier test would force a
             ;; re-index, which registers by reading; these tests are
             ;; about the files a scan skips.
             (vulpea-db--schema-rebuilt nil)
             (vulpea-db--settings-changed nil)
             (vulpea-db--parser-changed nil)
             (vulpea-db--plugin-schema-changed nil))
        (with-temp-file path
          (insert ":PROPERTIES:\n:ID: start-reg-id\n:END:\n#+TITLE: N\n"))
        (vulpea-db-update-file path)
        (clrhash org-id-locations)
        (setq org-id-files nil)
        (cl-letf (((symbol-function 'vulpea-db-sync--scan-files-async)
                   (lambda (dirs callback)
                     (funcall callback
                              (mapcan #'vulpea-db-sync--list-org-files dirs)))))
          (unwind-protect
              (let ((vulpea-db-autosync-mode t))
                (funcall body path))
            (vulpea-db-sync--stop)
            (delete-directory dir t)))))))

(defun vulpea-db-sync-test--with-blocking-start (setup body)
  "Call BODY after a blocking start of autosync over a fresh directory.
SETUP is called with the directory before the start, to write files
and set migration flags.  Autosync counts as on and async extraction
is on, as in a default configuration; BODY checks the database right
after the start returned."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-blocking-test-" t))
           (vulpea-db-sync-scan-on-enable 'blocking)
           (vulpea-db-async-extraction t)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--idle-timer nil)
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test #'equal))
           (vulpea-db-sync--processed-total 0)
           (vulpea-db--schema-rebuilt nil)
           (vulpea-db--settings-changed nil)
           (vulpea-db--parser-changed nil)
           (vulpea-db--plugin-schema-changed nil))
      (unwind-protect
          (progn
            (funcall setup dir)
            (let ((vulpea-db-autosync-mode t)
                  (inhibit-message t))
              (vulpea-db-sync--start))
            (funcall body dir))
        (vulpea-db-sync--stop)
        (vulpea-db-worker-stop)
        (delete-directory dir t)))))

(ert-deftest vulpea-db-sync-blocking-start-indexes-before-returning ()
  "A blocking start leaves the database complete when it returns.
That is the reason to choose it over the background scan - init code
right after enabling autosync can query every note - and it holds with
autosync on and the extraction worker enabled."
  (vulpea-db-sync-test--with-blocking-start
   (lambda (dir)
     (with-temp-file (expand-file-name "new.org" dir)
       (insert ":PROPERTIES:\n:ID: blocking-new\n:END:\n#+TITLE: New\n")))
   (lambda (_dir)
     (should (vulpea-db-get-by-id "blocking-new"))
     (should-not vulpea-db-sync--queue))))

(ert-deftest vulpea-db-sync-blocking-start-reindexes-before-returning ()
  "A migration re-index under a blocking start also finishes first.
After a schema or settings change every file is re-indexed; queued,
that would leave the database stale behind the returned start."
  (vulpea-db-sync-test--with-blocking-start
   (lambda (dir)
     (let ((path (expand-file-name "old.org" dir)))
       (with-temp-file path
         (insert ":PROPERTIES:\n:ID: blocking-old\n:END:\n#+TITLE: Old\n"))
       (vulpea-db-update-file path)
       ;; Change the file behind the database's back, then pretend the
       ;; settings changed: only the forced re-index picks it up
       (with-temp-file path
         (insert ":PROPERTIES:\n:ID: blocking-old\n:END:\n#+TITLE: Renamed\n"))
       (let ((row (vulpea-db--get-file-hash path)))
         (vulpea-db--update-file-hash path (plist-get row :hash)
                                      (nth 5 (file-attributes path 'integer))
                                      (file-attribute-size (file-attributes path))))
       (setq vulpea-db--settings-changed t)))
   (lambda (_dir)
     (should (equal (vulpea-note-title (vulpea-db-get-by-id "blocking-old"))
                    "Renamed"))
     (should-not vulpea-db-sync--queue))))

(ert-deftest vulpea-db-sync-queue-registers-unchanged-files-with-org-id ()
  "A queue batch registers the ids of files it skips as unchanged.
The batch already queries the files table for those paths; one more
query fetches their ids, and only the ones org-id lacks are written."
  (vulpea-db-sync-test--with-unchanged-indexed-file
   nil
   (lambda (path)
     (vulpea-db-sync--enqueue path)
     (vulpea-db-sync--process-queue)
     (should (equal (gethash "start-reg-id" org-id-locations)
                    (abbreviate-file-name path)))
     ;; Present already: the next batch writes nothing.
     (let ((files (copy-sequence org-id-files)))
       (vulpea-db-sync--enqueue path)
       (vulpea-db-sync--process-queue)
       (should (equal org-id-files files))))))

(ert-deftest vulpea-db-sync-start-registers-missing-org-ids-background ()
  "A background initial scan enqueues every file; the batches that skip
them as unchanged register what org-id is missing."
  (vulpea-db-sync-test--with-unchanged-indexed-file
   'background
   (lambda (path)
     (vulpea-db-sync--start)
     (should (null (gethash "start-reg-id" org-id-locations)))
     (vulpea-db-sync--process-queue)
     (should (equal (gethash "start-reg-id" org-id-locations)
                    (abbreviate-file-name path))))))

(ert-deftest vulpea-db-sync-start-registers-missing-org-ids-blocking ()
  "A blocking initial scan registers what org-id is missing for the
files it skips as unchanged, before it returns."
  (vulpea-db-sync-test--with-unchanged-indexed-file
   'blocking
   (lambda (path)
     (vulpea-db-sync--start)
     (should (equal (gethash "start-reg-id" org-id-locations)
                    (abbreviate-file-name path))))))

(ert-deftest vulpea-db-sync-start-no-scan-registers-nothing ()
  "With no scan on enable no file is looked at, so nothing is
registered either: opting out of the startup scan opts out of the
repair, and `vulpea-db-register-org-ids' remains for by-hand use."
  (vulpea-db-sync-test--with-unchanged-indexed-file
   nil
   (lambda (_path)
     (vulpea-db-sync--start)
     (vulpea-db-sync--process-queue)
     (should (zerop (hash-table-count org-id-locations))))))

;;; Manual Update Tests

(ert-deftest vulpea-db-sync-update-file-sync ()
  "Test manual sync update when autosync disabled."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: manual-id\n:END:\n#+TITLE: Manual\n"))
          (vulpea-db-autosync-mode nil))
      (unwind-protect
          (progn
            (vulpea-db-sync-update-file path)

            ;; Should be in database immediately
            (should (emacsql (vulpea-db)
                             [:select * :from notes :where (= id $s1)]
                             "manual-id")))
        (delete-file path)))))

(ert-deftest vulpea-db-sync-update-file-async ()
  "Test manual update queues when autosync enabled."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: async-id\n:END:\n#+TITLE: Async\n"))
          (vulpea-db-autosync-mode t)
          (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (vulpea-db-sync-update-file path)

            ;; Should be queued, not in database yet
            (should (= (length vulpea-db-sync--queue) 1)))
        (delete-file path)
        (setq vulpea-db-sync--queue nil)))))

;;; Catch-up Tests

(defmacro vulpea-db-sync-test--with-catch-up-state (&rest body)
  "Run BODY with a sync queue of its own and no migration pending.
Sync messages are silenced.  The queue's timer and the worker are
stopped afterwards."
  (declare (indent 0))
  `(let ((vulpea-db-sync--queue nil)
         (vulpea-db-sync--queue-tail nil)
         (vulpea-db-sync--queue-set (make-hash-table :test #'equal))
         (vulpea-db-sync--force-set (make-hash-table :test #'equal))
         (vulpea-db-sync--timer nil)
         (vulpea-db-sync--processing nil)
         (vulpea-db-sync--queue-total 0)
         (vulpea-db-sync--processed-total 0)
         (vulpea-db-sync--updated-total 0)
         (vulpea-db-sync-verbose nil)
         (vulpea-db--schema-rebuilt nil)
         (vulpea-db--settings-changed nil)
         (vulpea-db--parser-changed nil)
         (vulpea-db--plugin-schema-changed nil)
         (vulpea-db-worker--broken nil)
         (vulpea-db-worker--crash-times nil))
     (unwind-protect
         (progn ,@body)
       (when (timerp vulpea-db-sync--timer)
         (cancel-timer vulpea-db-sync--timer))
       (vulpea-db-worker-stop))))

(defun vulpea-db-sync-test--title (id)
  "Return the indexed title of the note with ID."
  (vulpea-note-title (vulpea-db-get-by-id id)))

(defun vulpea-db-sync-test--stamp-as-indexed (path)
  "Make the files row of PATH match the file on disk, content aside.
Change detection then skips PATH, so only a forced re-index reads
what it holds now."
  (let ((row (vulpea-db--get-file-hash path))
        (attrs (file-attributes path 'integer)))
    (vulpea-db--update-file-hash path (plist-get row :hash)
                                 (file-attribute-modification-time attrs)
                                 (file-attribute-size attrs))))

(ert-deftest vulpea-db-sync-catch-up-indexes-changes-on-disk ()
  "Catching up indexes what changed on disk since the last index.
Changed files are re-read, deleted ones forgotten and new ones
indexed.  Without autosync nothing else would do it."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((changed (expand-file-name "changed.org" root))
            (deleted (expand-file-name "deleted.org" root))
            (added (expand-file-name "added.org" root))
            (vulpea-db-autosync-mode nil))
        (vulpea-db-sync-test--write-note changed "catch-up-changed" "Before")
        (vulpea-db-sync-test--write-note deleted "catch-up-deleted" "Deleted")
        (vulpea-db-update-file changed)
        (vulpea-db-update-file deleted)
        ;; Behind the database's back
        (vulpea-db-sync-test--write-note changed "catch-up-changed" "After, longer")
        (delete-file deleted)
        (vulpea-db-sync-test--write-note added "catch-up-added" "Added")
        (vulpea-db-sync-catch-up)
        (should (equal (vulpea-db-sync-test--title "catch-up-changed")
                       "After, longer"))
        (should-not (vulpea-db-get-by-id "catch-up-deleted"))
        (should (equal (vulpea-db-sync-test--title "catch-up-added") "Added"))))))

(ert-deftest vulpea-db-sync-catch-up-after-background-start ()
  "Catching up right after a background start indexes before returning.
A script in a fresh `emacs --batch' is in this spot: the startup
scan lists files in a subprocess and indexes them from timers, and
neither runs while the script works, so its queries read the
database as the last session left it.  Catching up does the work in
the session, without starting the extraction worker."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (expand-file-name "note.org" root))
            (vulpea-db-sync-scan-on-enable 'background)
            (vulpea-db-async-extraction t)
            (vulpea-db-sync-external-method nil)
            (vulpea-db-sync--idle-timer nil)
            (vulpea-db-sync--watchers nil))
        (vulpea-db-sync-test--write-note path "catch-up-start" "Before")
        (vulpea-db-update-file path)
        (vulpea-db-sync-test--write-note path "catch-up-start" "After, longer")
        (unwind-protect
            (progn
              (vulpea-db-autosync-mode +1)
              (should (equal (vulpea-db-sync-test--title "catch-up-start")
                             "Before"))
              (vulpea-db-sync-catch-up)
              (should (equal (vulpea-db-sync-test--title "catch-up-start")
                             "After, longer"))
              (should-not vulpea-db-sync--queue)
              (should-not (process-live-p vulpea-db-worker--process)))
          (vulpea-db-autosync-mode -1))))))

(ert-deftest vulpea-db-sync-catch-up-runs-queued-forced-reindex ()
  "Files queued for a forced re-index are re-read before returning.
A schema or settings change queues every file that way, and change
detection would skip them all: their content did not change."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (expand-file-name "note.org" root))
            (vulpea-db-autosync-mode t)
            (vulpea-db-async-extraction t))
        (vulpea-db-sync-test--write-note path "catch-up-forced" "Old")
        (vulpea-db-update-file path)
        (vulpea-db-sync-test--write-note path "catch-up-forced" "Renamed")
        (vulpea-db-sync-test--stamp-as-indexed path)
        (vulpea-db-sync--enqueue path 'force)
        (vulpea-db-sync-catch-up)
        (should (equal (vulpea-db-sync-test--title "catch-up-forced") "Renamed"))
        (should-not vulpea-db-sync--queue)))))

(ert-deftest vulpea-db-sync-catch-up-runs-reindex-queued-by-its-scan ()
  "A re-index the scan itself queues is done before returning too.
Under autosync a dir-locals file changed since the last scan queues
its subtree for a forced re-index instead of indexing it there."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (expand-file-name "note.org" root))
            (dl (expand-file-name ".dir-locals.el" root))
            (vulpea-db-sync-reindex-on-dir-locals-change t)
            (vulpea-db-autosync-mode t)
            (vulpea-db-async-extraction t))
        (vulpea-db-sync-test--write-note path "catch-up-dir-locals" "Old")
        (vulpea-db-update-file path)
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        ;; Baseline, as an earlier scan would have recorded it
        (vulpea-db-sync--check-dir-locals (list path))
        (vulpea-db-sync-test--write-note path "catch-up-dir-locals" "Renamed")
        (vulpea-db-sync-test--stamp-as-indexed path)
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 100) (my-var . t))))"))
        (vulpea-db-sync-catch-up)
        (should (equal (vulpea-db-sync-test--title "catch-up-dir-locals")
                       "Renamed"))
        (should-not vulpea-db-sync--queue)))))

(ert-deftest vulpea-db-sync-catch-up-waits-for-the-worker ()
  "Requests the extraction worker holds have landed when it returns.
Otherwise their results would arrive while the caller already reads
the database."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (expand-file-name "note.org" root))
            (vulpea-db-async-extraction t))
        (vulpea-db-sync-test--write-note path "catch-up-worker" "Before")
        (vulpea-db-update-file path)
        (vulpea-db-sync-test--write-note path "catch-up-worker" "After, longer")
        (vulpea-db-worker-request path)
        (should (vulpea-db-worker-busy-p))
        (vulpea-db-sync-catch-up)
        (should-not (vulpea-db-worker-busy-p))
        (should (equal (vulpea-db-sync-test--title "catch-up-worker")
                       "After, longer"))))))

(ert-deftest vulpea-db-sync-catch-up-without-directories ()
  "Without sync directories there is nothing to scan, and no error.
Queued work is still done."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: catch-up-no-dirs\n:END:\n#+TITLE: Queued\n"))
            (vulpea-db-sync-directories nil))
        (unwind-protect
            (progn
              (vulpea-db-sync--enqueue path)
              (vulpea-db-sync-catch-up)
              (should (equal (vulpea-db-sync-test--title "catch-up-no-dirs")
                             "Queued"))
              (should-not vulpea-db-sync--queue))
          (delete-file path))))))

(ert-deftest vulpea-db-sync-catch-up-reads-queued-files-once ()
  "A queued file that also changed on disk is parsed once, not twice.
Queued work runs before the scan, which then finds it up to date.
After a schema change that is every file of the collection."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (expand-file-name "note.org" root))
            (vulpea-db-autosync-mode t)
            (vulpea-db-async-extraction t)
            (updates 0))
        (vulpea-db-sync-test--write-note path "catch-up-once" "Old")
        (vulpea-db-update-file path)
        (vulpea-db-sync-test--write-note path "catch-up-once" "Changed, longer")
        (vulpea-db-sync--enqueue path 'force)
        (let ((update (symbol-function 'vulpea-db-update-file)))
          (cl-letf (((symbol-function 'vulpea-db-update-file)
                     (lambda (file &rest args)
                       (when (equal file path)
                         (setq updates (1+ updates)))
                       (apply update file args))))
            (vulpea-db-sync-catch-up)))
        (should (= updates 1))
        (should (equal (vulpea-db-sync-test--title "catch-up-once")
                       "Changed, longer"))))))

(ert-deftest vulpea-db-sync-catch-up-keeps-files-outside-sync-directories ()
  "Catching up leaves notes outside `vulpea-db-sync-directories' alone.
A script may index its notes by hand without configuring the sync
directories; forgetting those notes would empty its database.
Pruning them stays with `vulpea-db-sync-full-scan'."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((outside (vulpea-test--create-temp-org-file
                      ":PROPERTIES:\n:ID: catch-up-outside\n:END:\n#+TITLE: Outside\n")))
        (unwind-protect
            (progn
              (vulpea-db-update-file outside)
              (vulpea-db-sync-catch-up)
              (should (vulpea-db-get-by-id "catch-up-outside")))
          (delete-file outside))))))

(ert-deftest vulpea-db-sync-catch-up-skips-missing-directories ()
  "A sync directory that does not exist is skipped, not an error.
The default is `org-directory', which a script may never create."
  (vulpea-test--with-temp-notes-dir
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (expand-file-name "note.org" root))
            (vulpea-db-sync-directories
             (list root (expand-file-name "missing/" root))))
        (vulpea-db-sync-test--write-note path "catch-up-missing" "Here")
        (vulpea-db-sync-catch-up)
        (should (vulpea-db-get-by-id "catch-up-missing"))))))

(ert-deftest vulpea-db-sync-catch-up-gives-up-on-a-locked-database ()
  "A database that stays locked is an error, not an endless retry.
The caller must not go on believing the database is current."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-catch-up-state
      (let ((path (vulpea-test--create-temp-org-file
                   ":PROPERTIES:\n:ID: catch-up-locked\n:END:\n#+TITLE: Locked\n"))
            (vulpea-db-sync-directories nil)
            (attempts 0))
        (unwind-protect
            (let ((execute (symbol-function 'sqlite-execute)))
              (vulpea-db-sync--enqueue path)
              (cl-letf (((symbol-function 'sqlite-execute)
                         (lambda (db statement &rest args)
                           (if (equal statement "BEGIN IMMEDIATE")
                               (progn
                                 (setq attempts (1+ attempts))
                                 (when (> attempts 1000)
                                   (error "Still retrying"))
                                 (signal 'sqlite-locked-error
                                         '("database is locked")))
                             (apply execute db statement args)))))
                (should-error (vulpea-db-sync-catch-up) :type 'user-error))
              (should (< attempts 1000)))
          (delete-file path))))))

(ert-deftest vulpea-db-sync-catch-up-refuses-inside-queue-processing ()
  "Called while the queue is mid-batch, it signals instead of returning.
Neither the queue nor the scan can run then, and returning would
claim a database that is not current."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-catch-up-state
      (let ((vulpea-db-sync--processing t)
            (vulpea-db-sync-directories nil))
        (should-error (vulpea-db-sync-catch-up) :type 'user-error)))))

;;; External Monitoring Tests

(ert-deftest vulpea-db-sync-external-setup-auto-with-fswatch ()
  "Test auto mode when fswatch is available."
  (skip-unless (executable-find "fswatch"))
  (let ((vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync--poll-timer nil)
        (vulpea-db-sync-external-method 'auto)
        (vulpea-db-sync-directories (list temporary-file-directory)))
    (unwind-protect
        (progn
          (vulpea-db-sync--setup-external-monitoring)
          ;; Should use fswatch
          (should vulpea-db-sync--fswatch-process)
          (should (process-live-p vulpea-db-sync--fswatch-process))
          (should-not vulpea-db-sync--poll-timer))
      (vulpea-db-sync--stop-external-monitoring))))

(ert-deftest vulpea-db-sync-external-setup-auto-without-fswatch ()
  "Test auto mode falls back to polling when fswatch unavailable."
  (skip-when (executable-find "fswatch"))
  (let ((vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync--poll-timer nil)
        (vulpea-db-sync-external-method 'auto)
        (vulpea-db-sync-directories (list temporary-file-directory)))
    (unwind-protect
        (progn
          (vulpea-db-sync--setup-external-monitoring)
          ;; Should use polling
          (should-not vulpea-db-sync--fswatch-process)
          (should vulpea-db-sync--poll-timer))
      (vulpea-db-sync--stop-external-monitoring))))

(ert-deftest vulpea-db-sync-external-setup-poll ()
  "Test polling mode setup."
  (let* ((test-dir (make-temp-file "vulpea-test-poll-" t))
         (vulpea-db-sync--poll-timer nil)
         (vulpea-db-sync-external-method 'poll)
         (vulpea-db-sync-directories (list test-dir)))
    (unwind-protect
        (progn
          ;; Create a test org file in the directory
          (with-temp-file (expand-file-name "test.org" test-dir)
            (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test\n"))
          (vulpea-db-sync--setup-external-monitoring)
          ;; Should have polling timer
          (should vulpea-db-sync--poll-timer)
          ;; The first poll records the baseline
          (should vulpea-db-sync--poll-baseline))
      (vulpea-db-sync--stop-external-monitoring)
      (when (file-directory-p test-dir)
        (delete-directory test-dir t)))))

(ert-deftest vulpea-db-sync-external-setup-nil ()
  "Test disabled external monitoring."
  (let ((vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync--poll-timer nil)
        (vulpea-db-sync-external-method nil))
    (vulpea-db-sync--setup-external-monitoring)
    ;; Should not setup anything
    (should-not vulpea-db-sync--fswatch-process)
    (should-not vulpea-db-sync--poll-timer)))

(ert-deftest vulpea-db-sync-external-stop ()
  "Test stopping external monitoring cleans up resources."
  (let* ((test-dir (make-temp-file "vulpea-test-stop-" t))
         (vulpea-db-sync--fswatch-process nil)
         (vulpea-db-sync--poll-timer nil)
         (vulpea-db-sync-external-method 'poll)
         (vulpea-db-sync-directories (list test-dir)))
    (unwind-protect
        (progn
          ;; Create a test org file in the directory
          (with-temp-file (expand-file-name "test.org" test-dir)
            (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test\n"))
          (vulpea-db-sync--setup-external-monitoring)
          (should vulpea-db-sync--poll-timer)
          (puthash "test" '(1 2 3) vulpea-db-sync--file-attributes)

          (vulpea-db-sync--stop-external-monitoring)

          ;; Should clean everything
          (should-not vulpea-db-sync--poll-timer)
          (should (= (hash-table-count vulpea-db-sync--file-attributes) 0)))
      (when (file-directory-p test-dir)
        (delete-directory test-dir t)))))

(ert-deftest vulpea-db-sync-setup-fswatch-idempotent ()
  "Test repeated fswatch setup does not spawn a second process."
  (skip-unless (executable-find "fswatch"))
  (let ((vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync-directories (list temporary-file-directory)))
    (unwind-protect
        (progn
          (vulpea-db-sync--setup-fswatch)
          (should vulpea-db-sync--fswatch-process)
          (let ((proc vulpea-db-sync--fswatch-process))
            ;; Second call must be a no-op: same live process, no orphan
            (vulpea-db-sync--setup-fswatch)
            (should (eq vulpea-db-sync--fswatch-process proc))
            (should (process-live-p proc))))
      (vulpea-db-sync--stop-external-monitoring))))

(defun vulpea-db-sync-test--fswatch-command (system)
  "Return the fswatch command `vulpea-db-sync--setup-fswatch' runs on SYSTEM."
  (let ((system-type system)
        (vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync-directories (list temporary-file-directory))
        (vulpea-db-sync-fswatch-path-style 'native)
        command)
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq command (plist-get args :command))
                 'fake-process)))
      (let ((inhibit-message t))
        (vulpea-db-sync--setup-fswatch)))
    command))

(ert-deftest vulpea-db-sync-setup-fswatch-short-latency ()
  "fswatch runs with a short latency where its default monitor allows it.

The default latency of a second delays every change made outside
Emacs by up to that long.  On FSEvents (macOS), inotify (Linux) and
the Windows monitor a short latency costs nothing measurable; the
kqueue monitor, the default on the BSDs, re-registers every watched
file on each turn, so there fswatch keeps its default."
  (dolist (system '(darwin gnu/linux windows-nt cygwin))
    (let ((command (vulpea-db-sync-test--fswatch-command system)))
      (should (= (string-to-number (cadr (member "--latency" command)))
                 0.1))))
  (should-not (member "--latency"
                      (vulpea-db-sync-test--fswatch-command 'berkeley-unix))))

(ert-deftest vulpea-db-sync-setup-fswatch-latency-locale-independent ()
  "The fswatch latency is written without a decimal separator.

An fswatch built with NLS reads the latency in the user's locale, so
where the decimal separator is a comma (sv_SE, de_DE, fr_FR) it
rejects \"0.1\" and exits at once.  Digits with an exponent read the
same in every locale."
  (dolist (system '(darwin gnu/linux windows-nt cygwin))
    (let* ((command (vulpea-db-sync-test--fswatch-command system))
           (latency (cadr (member "--latency" command))))
      (should (string-match-p "\\`[0-9]+\\(?:e[-+]?[0-9]+\\)?\\'" latency)))))

(ert-deftest vulpea-db-sync-stop-detaches-fswatch-sentinel ()
  "Stopping detaches the auto-restart sentinel before killing fswatch.

Without this, the kill triggers `vulpea-db-sync--fswatch-sentinel',
which schedules a respawn 2 seconds later - after any let-bound
configuration is gone - so a zombie fswatch comes back watching the
default `vulpea-db-sync-directories' and nothing ever stops it."
  (skip-unless (executable-find "fswatch"))
  (let ((vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync--fswatch-restart-timer nil)
        (vulpea-db-sync-directories (list temporary-file-directory)))
    (vulpea-db-sync--setup-fswatch)
    (let ((proc vulpea-db-sync--fswatch-process))
      (should (process-live-p proc))
      (vulpea-db-sync--stop-external-monitoring)
      ;; Inspected post-mortem: the process object outlives the kill.
      (should (eq (process-sentinel proc) #'ignore)))))

(ert-deftest vulpea-db-sync-stop-cancels-pending-fswatch-restart ()
  "Stopping cancels a restart already scheduled by the sentinel.

Covers the other half of the race: fswatch died on its own, the
sentinel scheduled the 2-second respawn, and monitoring is stopped
before the timer fires.  The timer must not survive the stop."
  (let* ((fired nil)
         (timer (run-at-time 3600 nil (lambda () (setq fired t))))
         (vulpea-db-sync--fswatch-process nil)
         (vulpea-db-sync--fswatch-restart-timer timer))
    (ignore fired)
    (vulpea-db-sync--stop-external-monitoring)
    (should-not vulpea-db-sync--fswatch-restart-timer)
    (should-not (memq timer timer-list))))

;;; fswatch that does not stay up
;;
;; An fswatch that exits right after it starts (an argument it
;; rejects, a broken install) dies the same way on every restart.
;; Restarting it forever fills *Messages* and leaves changes made
;; outside Emacs undetected, so after a few failed starts in a row
;; vulpea stops, says what fswatch complained about, and with the
;; `auto' method polls instead.

(defmacro vulpea-db-sync-test--with-dying-fswatch (&rest body)
  "Run BODY with fswatch state isolated and its fallbacks recorded.
Nothing is spawned or watched: `polling' is set when polling would
start, `watched' collects the directories that would get filenotify
watchers, and `warnings' collects the warnings displayed."
  (declare (indent 0))
  `(let ((polling nil)
         (watched nil)
         (warnings nil)
         (inhibit-message t)
         (vulpea-db-sync-directories (list temporary-file-directory))
         (vulpea-db-sync-external-method 'auto)
         (vulpea-db-sync--fswatch-process nil)
         (vulpea-db-sync--fswatch-restart-timer nil)
         (vulpea-db-sync--fswatch-buffer "")
         (vulpea-db-sync--fswatch-started-at (float-time))
         (vulpea-db-sync--fswatch-failed-starts 0)
         (vulpea-db-sync--fswatch-complaint nil)
         (vulpea-db-sync--fswatch-failure nil))
     (ignore polling watched warnings)
     (cl-letf (((symbol-function 'vulpea-db-sync--setup-polling)
                (lambda () (setq polling t)))
               ((symbol-function 'vulpea-db-sync--watch-directory)
                (lambda (dir &rest _) (push dir watched)))
               ((symbol-function 'display-warning)
                (lambda (_type message &rest _) (push message warnings))))
       (unwind-protect
           (progn ,@body)
         (when vulpea-db-sync--fswatch-restart-timer
           (cancel-timer vulpea-db-sync--fswatch-restart-timer))))))

(defun vulpea-db-sync-test--fswatch-dies (&optional event)
  "Report the death of an fswatch that has just been started.
EVENT is the sentinel event, an exit with code 3 by default.  A
restart the sentinel schedules is cancelled, as if it had fired and
spawned the next process."
  (when vulpea-db-sync--fswatch-restart-timer
    (cancel-timer vulpea-db-sync--fswatch-restart-timer)
    (setq vulpea-db-sync--fswatch-restart-timer nil))
  (setq vulpea-db-sync--fswatch-started-at (float-time))
  (vulpea-db-sync--fswatch-sentinel
   'dead-process (or event "exited abnormally with code 3\n")))

(ert-deftest vulpea-db-sync-fswatch-sentinel-restarts-dead-process ()
  "A dead fswatch is restarted after a delay."
  (vulpea-db-sync-test--with-dying-fswatch
    (setq vulpea-db-sync--fswatch-process 'dead-process)
    (vulpea-db-sync-test--fswatch-dies)
    (should-not vulpea-db-sync--fswatch-process)
    (should (memq vulpea-db-sync--fswatch-restart-timer timer-list))
    (should-not vulpea-db-sync--fswatch-failure)
    (should-not polling)
    (should-not warnings)))

(ert-deftest vulpea-db-sync-fswatch-gives-up-after-failed-starts ()
  "An fswatch that keeps exiting right after it starts is not restarted.

After `vulpea-db-sync--fswatch-max-failed-starts' such deaths in a
row the `auto' method does what it does without fswatch: it polls
and watches the sync directories with filenotify."
  (vulpea-db-sync-test--with-dying-fswatch
    (dotimes (_ (1- vulpea-db-sync--fswatch-max-failed-starts))
      (vulpea-db-sync-test--fswatch-dies)
      (should vulpea-db-sync--fswatch-restart-timer))
    (should-not polling)
    (vulpea-db-sync-test--fswatch-dies)
    (should-not vulpea-db-sync--fswatch-restart-timer)
    (should vulpea-db-sync--fswatch-failure)
    (should polling)
    (should (equal watched vulpea-db-sync-directories))
    (should (= 1 (length warnings)))
    (should (string-match-p "polling" (car warnings)))))

(ert-deftest vulpea-db-sync-fswatch-give-up-says-why ()
  "The warning carries what fswatch printed and how it exited.

fswatch explains itself on its output (\"Invalid value: 0.1\"), which
is all there is to go on: the exit code alone says nothing."
  (vulpea-db-sync-test--with-dying-fswatch
    (dotimes (_ vulpea-db-sync--fswatch-max-failed-starts)
      (setq vulpea-db-sync--fswatch-complaint nil)
      (vulpea-db-sync--fswatch-filter nil "Invalid value: 0.1\n")
      (vulpea-db-sync-test--fswatch-dies))
    (should (string-match-p "exited abnormally with code 3"
                            vulpea-db-sync--fswatch-failure))
    (should (string-match-p "Invalid value: 0\\.1"
                            vulpea-db-sync--fswatch-failure))
    (should (string-match-p "Invalid value: 0\\.1" (car warnings)))))

(ert-deftest vulpea-db-sync-fswatch-give-up-explicit-method ()
  "With the `fswatch' method a dying fswatch is given up on without polling.

The method asks for fswatch and nothing else, so there is no
fallback; the warning says external changes are not picked up."
  (vulpea-db-sync-test--with-dying-fswatch
    (let ((vulpea-db-sync-external-method 'fswatch))
      (dotimes (_ vulpea-db-sync--fswatch-max-failed-starts)
        (vulpea-db-sync-test--fswatch-dies))
      (should-not vulpea-db-sync--fswatch-restart-timer)
      (should vulpea-db-sync--fswatch-failure)
      (should-not polling)
      (should-not watched)
      (should (= 1 (length warnings)))
      (should (string-match-p "not picked up" (car warnings))))))

(ert-deftest vulpea-db-sync-fswatch-long-run-is-not-a-failed-start ()
  "An fswatch that ran for a while before dying is restarted as before.

Only deaths right after a start count towards giving up: a process
that stayed up proved its arguments and environment work, so its
death starts the count over."
  (vulpea-db-sync-test--with-dying-fswatch
    (dotimes (_ (1- vulpea-db-sync--fswatch-max-failed-starts))
      (vulpea-db-sync-test--fswatch-dies))
    (dotimes (_ (* 2 vulpea-db-sync--fswatch-max-failed-starts))
      (cancel-timer vulpea-db-sync--fswatch-restart-timer)
      (setq vulpea-db-sync--fswatch-started-at
            (- (float-time) vulpea-db-sync--fswatch-min-uptime 1))
      (vulpea-db-sync--fswatch-sentinel 'dead-process "killed\n")
      (should (memq vulpea-db-sync--fswatch-restart-timer timer-list)))
    (should (= 0 vulpea-db-sync--fswatch-failed-starts))
    (should-not vulpea-db-sync--fswatch-failure)
    (should-not polling)))

(ert-deftest vulpea-db-sync-fswatch-long-run-death-omits-complaint ()
  "The restart message of a long-lived fswatch leaves its complaint out.

The complaint is the first thing the process printed, so for one
that then ran for a while it is old news, not the cause of death."
  (vulpea-db-sync-test--with-dying-fswatch
    (let ((inhibit-message nil)
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format-string &rest args)
                   (push (apply #'format format-string args) messages))))
        (vulpea-db-sync--fswatch-filter nil "inotify_add_watch: Permission denied\n")
        (setq vulpea-db-sync--fswatch-started-at
              (- (float-time) vulpea-db-sync--fswatch-min-uptime 1))
        (vulpea-db-sync--fswatch-sentinel 'dead-process "killed\n"))
      (should (seq-some (lambda (m) (string-match-p "killed" m)) messages))
      (should-not (seq-some (lambda (m) (string-match-p "Permission denied" m))
                            messages)))))

(ert-deftest vulpea-db-sync-fswatch-filter-keeps-first-complaint ()
  "The filter remembers the first line of fswatch output that is not an event.

Events carry the `|||' separator of the output format; anything
else is fswatch talking.  The first such line names the problem (an
unknown option is followed by the whole usage text)."
  (vulpea-db-sync-test--with-dying-fswatch
    (vulpea-db-sync--fswatch-filter nil "/elsewhere/note.org|||Updated\n")
    (should-not vulpea-db-sync--fswatch-complaint)
    (vulpea-db-sync--fswatch-filter
     nil "fswatch: unrecognized option `--bogus'\nUsage:\n")
    (should (equal vulpea-db-sync--fswatch-complaint
                   "fswatch: unrecognized option `--bogus'"))))

(ert-deftest vulpea-db-sync-fswatch-fresh-start-forgets-failures ()
  "Starting fswatch anew clears what an earlier run left behind.

A start that is not a restart by the sentinel (the mode is toggled,
a sync directory is added or removed) may run with a fixed fswatch
or other arguments, so it gets the full number of attempts.  A
restart by the sentinel keeps the count: it is what the count is
about."
  (vulpea-db-sync-test--with-dying-fswatch
    (cl-letf (((symbol-function 'make-process)
               (lambda (&rest _) 'fake-process)))
      (setq vulpea-db-sync--fswatch-failed-starts 2
            vulpea-db-sync--fswatch-complaint "Invalid value: 0.1")
      (vulpea-db-sync--setup-fswatch 'retry)
      (should (= 2 vulpea-db-sync--fswatch-failed-starts))
      (should-not vulpea-db-sync--fswatch-complaint)
      (setq vulpea-db-sync--fswatch-process nil
            vulpea-db-sync--fswatch-failure "exited abnormally with code 3")
      (vulpea-db-sync--setup-fswatch)
      (should (= 0 vulpea-db-sync--fswatch-failed-starts))
      (should-not vulpea-db-sync--fswatch-failure))))

(ert-deftest vulpea-db-sync-stop-forgets-fswatch-failure ()
  "Stopping external monitoring clears the record of a given-up fswatch."
  (vulpea-db-sync-test--with-dying-fswatch
    (let ((vulpea-db-sync--poll-timer nil))
      (dotimes (_ vulpea-db-sync--fswatch-max-failed-starts)
        (vulpea-db-sync-test--fswatch-dies))
      (should vulpea-db-sync--fswatch-failure)
      (vulpea-db-sync--stop-external-monitoring)
      (should-not vulpea-db-sync--fswatch-failure)
      (should (= 0 vulpea-db-sync--fswatch-failed-starts)))))

(ert-deftest vulpea-db-sync-fswatch-rejected-argument-falls-back ()
  "A real fswatch that rejects its arguments ends up replaced by polling."
  (skip-unless (executable-find "fswatch"))
  (let* ((dir (make-temp-file "vulpea-fswatch-dying-" t))
         (warnings nil)
         (inhibit-message t)
         (vulpea-db-sync-directories (list dir))
         (vulpea-db-sync-external-method 'auto)
         (vulpea-db-sync--fswatch-restart-delay 0.05)
         (vulpea-db-sync--fswatch-process nil)
         (vulpea-db-sync--fswatch-restart-timer nil)
         (vulpea-db-sync--fswatch-failed-starts 0)
         (vulpea-db-sync--fswatch-complaint nil)
         (vulpea-db-sync--fswatch-failure nil)
         (vulpea-db-sync--poll-timer nil)
         (vulpea-db-sync--watchers nil)
         (vulpea-db-sync--file-attributes (make-hash-table :test 'equal)))
    (unwind-protect
        (cl-letf (((symbol-function 'vulpea-db-sync--fswatch-latency-args)
                   (lambda () '("--latency" "bogus")))
                  ((symbol-function 'display-warning)
                   (lambda (_type message &rest _) (push message warnings))))
          (vulpea-db-sync--setup-external-monitoring)
          (with-timeout (10 (ert-fail "fswatch was never given up on"))
            (while (not vulpea-db-sync--fswatch-failure)
              (accept-process-output nil 0.05)))
          (should-not vulpea-db-sync--fswatch-process)
          (should (string-match-p "Invalid value: bogus"
                                  vulpea-db-sync--fswatch-failure))
          (should (= 1 (length warnings)))
          (should vulpea-db-sync--poll-timer))
      (vulpea-db-sync--stop-external-monitoring)
      (vulpea-db-sync--unwatch-root (file-name-as-directory dir))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-setup-polling-idempotent ()
  "Test repeated polling setup does not leak a second timer."
  (let* ((test-dir (make-temp-file "vulpea-test-poll-idem-" t))
         (vulpea-db-sync--poll-timer nil)
         (vulpea-db-sync-directories (list test-dir)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "test.org" test-dir)
            (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test\n"))
          (vulpea-db-sync--setup-polling)
          (should vulpea-db-sync--poll-timer)
          (let ((timer vulpea-db-sync--poll-timer))
            ;; Second call must be a no-op: same timer, still scheduled
            (vulpea-db-sync--setup-polling)
            (should (eq vulpea-db-sync--poll-timer timer))
            (should (memq timer timer-list))))
      (vulpea-db-sync--stop-external-monitoring)
      (when (file-directory-p test-dir)
        (delete-directory test-dir t)))))

;;; Polling cost
;;
;; Every poll stats each tracked file on the main thread, about 1s
;; at 100k files.  A bulk sync must not pay for that every tick, and
;; an idle session must not spend most of its time polling.

(defmacro vulpea-db-sync-test--with-poll-stub (&rest body)
  "Run BODY with the poll listing stubbed out.
`vulpea-db-sync--scan-files-async' returns the files of the sync
directories at once; `launches' counts its calls and `callbacks'
collects the callbacks it was given (when `deliver' is nil they are
not called)."
  (declare (indent 0))
  `(let ((launches 0)
         (callbacks nil)
         (deliver t)
         (vulpea-db-sync--poll-scan-in-progress nil)
         (vulpea-db-sync--poll-not-before 0)
         (vulpea-db-sync--poll-baseline nil)
         (vulpea-db-sync--file-attributes (make-hash-table :test 'equal))
         (vulpea-db-sync--queue nil)
         (vulpea-db-sync--queue-tail nil)
         (vulpea-db-sync--queue-set (make-hash-table :test 'equal)))
     (ignore launches callbacks deliver)
     (cl-letf (((symbol-function 'vulpea-db-sync--scan-files-async)
                (lambda (dirs callback)
                  (setq launches (1+ launches))
                  (push callback callbacks)
                  (when deliver
                    (funcall callback
                             (mapcan #'vulpea-db-sync--list-org-files dirs))))))
       ,@body)))

(ert-deftest vulpea-db-sync-polling-skips-while-syncing ()
  "A poll tick does nothing while files wait in the sync queue.
Files a poll would find changed are picked up by the first poll
after the sync drains, so a bulk sync does not pay for a full
comparison every tick."
  (let* ((dir (make-temp-file "vulpea-poll-busy-" t))
         (vulpea-db-sync-directories (list dir)))
    (unwind-protect
        (vulpea-db-sync-test--with-poll-stub
          (setq vulpea-db-sync--queue (list (cons "/elsewhere.org" 0)))
          (vulpea-db-sync--check-external-changes)
          (should (= 0 launches))
          (setq vulpea-db-sync--queue nil)
          (vulpea-db-sync--check-external-changes)
          (should (= 1 launches)))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-skips-while-worker-busy ()
  "A poll tick does nothing while the worker has files in flight."
  (let* ((dir (make-temp-file "vulpea-poll-worker-" t))
         (vulpea-db-sync-directories (list dir)))
    (unwind-protect
        (vulpea-db-sync-test--with-poll-stub
          (cl-letf (((symbol-function 'vulpea-db-worker-busy-p)
                     (lambda () t)))
            (vulpea-db-sync--check-external-changes))
          (should (= 0 launches)))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-paces-by-cost ()
  "A poll that takes long pushes the next one back.
Polling may take at most `vulpea-db-sync--poll-max-share' of the
time, so ticks inside that window are skipped."
  (let* ((dir (make-temp-file "vulpea-poll-pace-" t))
         (vulpea-db-sync-directories (list dir))
         (vulpea-db-sync-poll-interval 0.01))
    (unwind-protect
        (vulpea-db-sync-test--with-poll-stub
          (cl-letf (((symbol-function
                      'vulpea-db-sync--check-external-changes-with-files)
                     (lambda (_files) (sleep-for 0.05))))
            (vulpea-db-sync--check-external-changes)
            (should (= 1 launches))
            ;; 50ms of comparison buys at least 0.5s of quiet
            (should (> vulpea-db-sync--poll-not-before
                       (+ (float-time) 0.3)))
            (vulpea-db-sync--check-external-changes)
            (should (= 1 launches))
            (should-not vulpea-db-sync--poll-scan-in-progress)))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-paced-interval-for-doctor ()
  "The effective poll interval reflects the cost of the last poll."
  (let ((vulpea-db-sync-poll-interval 2)
        (vulpea-db-sync--poll-cost 0.05))
    (should (= 2 (vulpea-db-sync--poll-effective-interval)))
    (setq vulpea-db-sync--poll-cost 0.6)
    (should (< 5.9 (vulpea-db-sync--poll-effective-interval) 6.1))))

(ert-deftest vulpea-db-sync-polling-setup-does-not-list-synchronously ()
  "Starting the polling backend does not stat the collection.
The baseline comes from the first poll's own listing instead."
  (let* ((dir (make-temp-file "vulpea-poll-lazy-" t))
         (vulpea-db-sync-directories (list dir))
         (vulpea-db-sync--poll-timer nil)
         (vulpea-db-sync--poll-baseline nil)
         (vulpea-db-sync--file-attributes (make-hash-table :test 'equal)))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name "a.org" dir)
            (insert "#+title: A\n"))
          (cl-letf (((symbol-function 'vulpea-db-sync--list-org-files)
                     (lambda (&rest _) (error "Listed synchronously"))))
            (vulpea-db-sync--setup-polling))
          (should vulpea-db-sync--poll-timer)
          (should vulpea-db-sync--poll-baseline)
          (should (= 0 (hash-table-count vulpea-db-sync--file-attributes))))
      (vulpea-db-sync--stop-external-monitoring)
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-baseline-pass ()
  "The first poll records the collection without enqueueing it.
Only files modified after polling started are queued; later polls
compare against the recorded state as usual."
  (let* ((dir (make-temp-file "vulpea-poll-baseline-" t))
         (old (expand-file-name "old.org" dir))
         (fresh (expand-file-name "fresh.org" dir))
         (vulpea-db-sync-directories (list dir)))
    (unwind-protect
        (vulpea-db-sync-test--with-poll-stub
          (with-temp-file old (insert "#+title: Old\n"))
          (with-temp-file fresh (insert "#+title: Fresh\n"))
          (set-file-times old (time-subtract nil 3600))
          (setq vulpea-db-sync--poll-baseline (float-time))
          (set-file-times fresh (time-add nil 10))
          (vulpea-db-sync--check-external-changes)
          (should-not vulpea-db-sync--poll-baseline)
          (should (gethash old vulpea-db-sync--file-attributes))
          (should (gethash fresh vulpea-db-sync--file-attributes))
          (should-not (assoc old vulpea-db-sync--queue))
          (should (assoc fresh vulpea-db-sync--queue))
          ;; A later poll diffs against the baseline
          (setq vulpea-db-sync--queue nil
                vulpea-db-sync--queue-tail nil)
          (clrhash vulpea-db-sync--queue-set)
          (setq vulpea-db-sync--poll-not-before 0)
          (set-file-times old (time-subtract nil 60))
          (vulpea-db-sync--check-external-changes)
          (should (assoc old vulpea-db-sync--queue))
          (should-not (assoc fresh vulpea-db-sync--queue)))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-stat-skips-handler-lookup ()
  "Under local roots, polling stats files without file name handlers.
Matching every path against `file-name-handler-alist' is about half
the cost of a stat; a root that has a handler keeps it."
  (let* ((dir (make-temp-file "vulpea-poll-handler-" t))
         (file (expand-file-name "a.org" dir))
         (calls 0)
         (handler (lambda (operation &rest args)
                    (when (eq operation 'file-attributes)
                      (setq calls (1+ calls)))
                    (let ((inhibit-file-name-handlers
                           (cons 'vulpea-db-sync-test--handler
                                 inhibit-file-name-handlers))
                          (inhibit-file-name-operation operation))
                      (apply operation args))))
         (vulpea-db-sync-directories (list dir)))
    (unwind-protect
        (progn
          (with-temp-file file (insert "#+title: A\n"))
          (fset 'vulpea-db-sync-test--handler handler)
          ;; A handler for the files only: the root has none, skipped
          (let ((file-name-handler-alist
                 (cons (cons "\\.org\\'" 'vulpea-db-sync-test--handler)
                       file-name-handler-alist))
                (vulpea-db-sync--file-attributes
                 (make-hash-table :test 'equal)))
            (vulpea-db-sync--check-external-changes-with-files (list file))
            (should (= 0 calls))
            (should (gethash file vulpea-db-sync--file-attributes)))
          ;; A handler for the root: every stat goes through it
          (let ((file-name-handler-alist
                 (cons (cons (concat "\\`" (regexp-quote dir))
                             'vulpea-db-sync-test--handler)
                       file-name-handler-alist))
                (vulpea-db-sync--file-attributes
                 (make-hash-table :test 'equal)))
            (vulpea-db-sync--check-external-changes-with-files (list file))
            (should (> calls 0))
            (should (gethash file vulpea-db-sync--file-attributes))))
      (fmakunbound 'vulpea-db-sync-test--handler)
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-drops-stale-listing ()
  "A listing that lands after polling stopped is ignored.
It also must not clear the in-progress flag of a newer poll."
  (let* ((dir (make-temp-file "vulpea-poll-stale-" t))
         (file (expand-file-name "a.org" dir))
         (vulpea-db-sync-directories (list dir))
         (vulpea-db-sync--poll-timer nil))
    (unwind-protect
        (vulpea-db-sync-test--with-poll-stub
          (with-temp-file file (insert "#+title: A\n"))
          (setq deliver nil)
          (vulpea-db-sync--setup-polling)
          (vulpea-db-sync--check-external-changes)
          (should vulpea-db-sync--poll-scan-in-progress)
          (vulpea-db-sync--stop-external-monitoring)
          (should-not vulpea-db-sync--poll-scan-in-progress)
          (vulpea-db-sync--setup-polling)
          (vulpea-db-sync--check-external-changes)
          (should (= 2 launches))
          ;; The first poll's listing lands now
          (funcall (cadr callbacks) (list file))
          (should (= 0 (hash-table-count vulpea-db-sync--file-attributes)))
          (should-not vulpea-db-sync--queue)
          (should vulpea-db-sync--poll-scan-in-progress))
      (vulpea-db-sync--stop-external-monitoring)
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-detects-changes ()
  "Test polling detects file modifications."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((test-dir (make-temp-file "vulpea-test-changes-" t))
           (path (expand-file-name "test.org" test-dir))
           (vulpea-db-sync-directories (list test-dir))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            ;; Create initial file
            (with-temp-file path
              (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Version 1\n"))

            ;; Initialize cache
            (vulpea-db-sync--update-file-attributes-cache)
            (should (gethash path vulpea-db-sync--file-attributes))

            ;; Modify file
            (sleep-for 0.1)  ; Ensure different mtime
            (with-temp-file path
              (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Version 2\n"))

            ;; Check for changes
            (vulpea-db-sync--check-external-changes-with-files
             (vulpea-db-sync--list-org-files test-dir))

            ;; Should be queued
            (should (assoc path vulpea-db-sync--queue)))
        (when (file-directory-p test-dir)
          (delete-directory test-dir t))))))

(ert-deftest vulpea-db-sync-polling-ignores-unchanged ()
  "Test polling skips unchanged files."
  (let* ((test-dir (make-temp-file "vulpea-test-unchanged-" t))
         (path (expand-file-name "test.org" test-dir))
         (vulpea-db-sync-directories (list test-dir))
         (vulpea-db-sync--queue nil))
    (unwind-protect
        (progn
          ;; Create initial file
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: test-id\n:END:\n#+TITLE: Test\n"))

          ;; Initialize cache
          (vulpea-db-sync--update-file-attributes-cache)

          ;; Check without modifying
          (vulpea-db-sync--check-external-changes-with-files
           (vulpea-db-sync--list-org-files test-dir))

          ;; Should not be queued
          (should-not (assoc path vulpea-db-sync--queue)))
      (when (file-directory-p test-dir)
        (delete-directory test-dir t)))))

;;; Cleanup Tests

(ert-deftest vulpea-db-sync-cleanup-deleted-files-using-keeps-file-created-after-snapshot ()
  "A file indexed after EXISTING-FILES was captured survives cleanup.

`vulpea-db-sync--cleanup-deleted-files-using' is fed a snapshot from
an async directory scan.  A file created (and indexed via
`vulpea-db-update-file') after that snapshot was taken but before the
cleanup callback runs is absent from the snapshot even though it is
live on disk; cleanup must not treat it as deleted."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((other-file (vulpea-test--create-temp-org-file
                        ":PROPERTIES:\n:ID: other-id\n:END:\n#+TITLE: Other\n"))
           (new-file (vulpea-test--create-temp-org-file
                      ":PROPERTIES:\n:ID: late-id\n:END:\n#+TITLE: Late\n"))
           ;; Only a tracked file is rechecked on disk, so the scan's
           ;; own directory has to be synced.
           (vulpea-db-sync-directories
            (list (file-name-directory new-file))))
      (unwind-protect
          (progn
            (vulpea-db-update-file other-file)
            ;; Snapshot predates NEW-FILE's creation and indexing: it
            ;; only knows about OTHER-FILE.
            (vulpea-db-update-file new-file)

            (vulpea-db-sync--cleanup-deleted-files-using (list other-file))

            (should (vulpea-db-get-by-id "late-id")))
        (delete-file other-file)
        (delete-file new-file)))))

(ert-deftest vulpea-db-sync-cleanup-deleted-files-purges-orphan-notes ()
  "Cleanup removes notes rows whose path has no files row.

A crash or rename race can leave notes rows pointing at a path
that is gone from both disk and the files table.  Such orphans
shadow re-indexing (the id is taken) and resolve to dead paths,
so cleanup must purge them even though no files row references
them."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((live-file (vulpea-test--create-temp-org-file
                      ":PROPERTIES:\n:ID: live-id\n:END:\n#+TITLE: Live\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file live-file)

            ;; Orphan: notes row without files row, path gone from disk
            (vulpea-db--insert-note
             :id "orphan-id"
             :path "/nonexistent/orphan.org"
             :level 0
             :pos 0
             :title "Orphan"
             :modified-at "2025-11-16 10:00:00")

            (vulpea-db-sync--cleanup-deleted-files)

            (should (vulpea-db-get-by-id "live-id"))
            (should-not (vulpea-db-get-by-id "orphan-id")))
        (delete-file live-file)))))

(ert-deftest vulpea-db-sync-cleanup-deleted-files-using-purges-orphan-notes ()
  "Set-based cleanup purges orphan notes rows too."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((live-file (vulpea-test--create-temp-org-file
                      ":PROPERTIES:\n:ID: live-id\n:END:\n#+TITLE: Live\n")))
      (unwind-protect
          (progn
            (vulpea-db-update-file live-file)

            (vulpea-db--insert-note
             :id "orphan-id"
             :path "/nonexistent/orphan.org"
             :level 0
             :pos 0
             :title "Orphan"
             :modified-at "2025-11-16 10:00:00")

            (vulpea-db-sync--cleanup-deleted-files-using (list live-file))

            (should (vulpea-db-get-by-id "live-id"))
            (should-not (vulpea-db-get-by-id "orphan-id")))
        (delete-file live-file)))))

(ert-deftest vulpea-db-sync-cleanup-untracked-files ()
  "Test that narrowing sync directories removes untracked files from database."
  (vulpea-test--with-temp-db
    (let* ((dir1 (make-temp-file "vulpea-test-dir1-" t))
           (dir2 (make-temp-file "vulpea-test-dir2-" t))
           (file1 (expand-file-name "note1.org" dir1))
           (file2 (expand-file-name "note2.org" dir2))
           (vulpea-db-sync-directories (list dir1 dir2)))
      (unwind-protect
          (progn
            ;; Create files in both directories
            (with-temp-file file1
              (insert ":PROPERTIES:\n:ID: id-1\n:END:\n#+TITLE: Note 1\n"))
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: id-2\n:END:\n#+TITLE: Note 2\n"))

            ;; Index both files
            (vulpea-db)  ; Initialize database
            (vulpea-db-update-file file1)
            (vulpea-db-update-file file2)

            ;; Verify both are in database
            (should (vulpea-db-get-by-id "id-1"))
            (should (vulpea-db-get-by-id "id-2"))
            (should (= 2 (vulpea-db-count-notes)))

            ;; Narrow to only dir1
            (setq vulpea-db-sync-directories (list dir1))

            ;; Run cleanup
            (let ((removed (vulpea-db-sync--cleanup-untracked-files)))
              (should (= 1 removed)))

            ;; Verify only file1 remains
            (should (vulpea-db-get-by-id "id-1"))
            (should-not (vulpea-db-get-by-id "id-2"))
            (should (= 1 (vulpea-db-count-notes))))
        (when (file-directory-p dir1)
          (delete-directory dir1 t))
        (when (file-directory-p dir2)
          (delete-directory dir2 t))))))

(ert-deftest vulpea-db-sync-cleanup-untracked-files-strict-prefix ()
  "Ensure cleanup treats similarly named directories as untracked."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-test-dir-" t))
           (similar (concat dir "-archive"))
           (tracked-file (expand-file-name "note1.org" dir))
           (external-file (expand-file-name "note2.org" similar))
           (vulpea-db-sync-directories (list dir)))
      (unwind-protect
          (progn
            (make-directory similar t)
            (with-temp-file tracked-file
              (insert ":PROPERTIES:\n:ID: tracked\n:END:\n#+TITLE: Tracked\n"))
            (with-temp-file external-file
              (insert ":PROPERTIES:\n:ID: external\n:END:\n#+TITLE: External\n"))

            (vulpea-db)
            (vulpea-db-update-file tracked-file)
            (vulpea-db-update-file external-file)

            (should (= 1 (vulpea-db-sync--cleanup-untracked-files)))
            (should (vulpea-db-get-by-id "tracked"))
            (should-not (vulpea-db-get-by-id "external")))
        (when (file-directory-p dir)
          (delete-directory dir t))
        (when (file-directory-p similar)
          (delete-directory similar t))))))

(ert-deftest vulpea-db-sync-tracked-file-p-basic ()
  "A path counts as tracked only when it lives under a synced directory."
  (let* ((dir (file-truename (make-temp-file "vulpea-tracked-" t)))
         (vulpea-db-sync-directories (list dir)))
    (unwind-protect
        (progn
          ;; inside the directory
          (should (vulpea-db-sync-tracked-file-p
                   (expand-file-name "note.org" dir)))
          ;; a file in a subdirectory (fswatch reports these on creation)
          (should (vulpea-db-sync-tracked-file-p
                   (expand-file-name "journal/2026.org" dir)))
          ;; a sibling that merely shares a name prefix
          (should-not (vulpea-db-sync-tracked-file-p
                       (concat dir "-archive/note.org")))
          ;; somewhere else entirely
          (should-not (vulpea-db-sync-tracked-file-p "/tmp/elsewhere/x.org"))
          ;; a relative path is rejected
          (should-not (vulpea-db-sync-tracked-file-p "note.org"))
          ;; nil path
          (should-not (vulpea-db-sync-tracked-file-p nil)))
      (delete-directory dir t)))
  ;; with no directories configured, nothing is tracked
  (let ((vulpea-db-sync-directories nil))
    (should-not (vulpea-db-sync-tracked-file-p "/tmp/vault/note.org"))))

(ert-deftest vulpea-db-sync-tracked-file-p-symlink ()
  "Symlinked directories match whichever side of the check carries the link.

fswatch on macOS reports resolved paths, so a symlinked
`vulpea-db-sync-directories' entry has to resolve both sides before
comparing."
  (let* ((real (file-truename (make-temp-file "vulpea-tracked-real-" t)))
         (link (concat (file-truename
                        (make-temp-file "vulpea-tracked-link-" t))
                       "/vault")))
    (unwind-protect
        (progn
          (make-symbolic-link real link)
          ;; directory is the symlink, path is the resolved location
          (let ((vulpea-db-sync-directories (list link)))
            (should (vulpea-db-sync-tracked-file-p
                     (expand-file-name "note.org" real))))
          ;; directory is the resolved location, path goes through the link
          (let ((vulpea-db-sync-directories (list real)))
            (should (vulpea-db-sync-tracked-file-p
                     (expand-file-name "note.org" link))))
          ;; an outside file is still rejected through the link
          (let ((vulpea-db-sync-directories (list link)))
            (should-not (vulpea-db-sync-tracked-file-p "/tmp/elsewhere/x.org"))))
      (when (file-symlink-p link) (delete-file link))
      (delete-directory real t)
      (delete-directory (file-name-directory link) t))))

(ert-deftest vulpea-db-sync-full-scan-cleans-untracked ()
  "Test that full-scan automatically cleans up untracked files."
  (vulpea-test--with-temp-db
    (let* ((dir1 (make-temp-file "vulpea-test-dir1-" t))
           (dir2 (make-temp-file "vulpea-test-dir2-" t))
           (subdir (expand-file-name "journal" dir1))
           (file1 (expand-file-name "note1.org" dir1))
           (file2 (expand-file-name "note2.org" subdir))
           (file3 (expand-file-name "note3.org" dir2))
           (vulpea-db-sync-directories (list dir1 dir2)))
      (unwind-protect
          (progn
            ;; Create subdirectory
            (make-directory subdir t)

            ;; Create files
            (with-temp-file file1
              (insert ":PROPERTIES:\n:ID: id-1\n:END:\n#+TITLE: Note 1\n"))
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: id-2\n:END:\n#+TITLE: Note 2\n"))
            (with-temp-file file3
              (insert ":PROPERTIES:\n:ID: id-3\n:END:\n#+TITLE: Note 3\n"))

            ;; Initialize and index all files
            (vulpea-db)
            (vulpea-db-update-file file1)
            (vulpea-db-update-file file2)
            (vulpea-db-update-file file3)

            ;; Verify all are in database
            (should (= 3 (vulpea-db-count-notes)))

            ;; Narrow to only journal subdirectory
            (setq vulpea-db-sync-directories (list subdir))

            ;; Run full scan (should clean up file1 and file3)
            (vulpea-db-sync-full-scan)

            ;; Verify only file2 remains
            (should-not (vulpea-db-get-by-id "id-1"))
            (should (vulpea-db-get-by-id "id-2"))
            (should-not (vulpea-db-get-by-id "id-3"))
            (should (= 1 (vulpea-db-count-notes))))
        (when (file-directory-p dir1)
          (delete-directory dir1 t))
        (when (file-directory-p dir2)
          (delete-directory dir2 t))))))

(ert-deftest vulpea-db-sync-watch-directory-ignores-symlinks ()
  "Watching a directory should not recurse into symlink loops."
  (let* ((root (make-temp-file "vulpea-watch-root-" t))
         (child (expand-file-name "notes" root))
         (link (expand-file-name "loop" child))
         (vulpea-db-sync--watchers nil))
    (unwind-protect
        (progn
          (make-directory child t)
          ;; Create a symlink pointing back to root to simulate a loop
          (make-symbolic-link root link t)
          (vulpea-db-sync--watch-directory root)
          (should (assoc root vulpea-db-sync--watchers))
          (should (assoc child vulpea-db-sync--watchers))
          (should-not (assoc link vulpea-db-sync--watchers)))
      (dolist (entry vulpea-db-sync--watchers)
        (file-notify-rm-watch (cdr entry)))
      (when (file-directory-p root)
        (delete-directory root t)))))

(ert-deftest vulpea-db-sync-watch-directory-symlinked-root ()
  "A configured root that is a symlink is watched through its truename.

`file-notify-add-watch' does not follow symlinks (inotify uses
dont-follow), so the watch must land on the resolved directory.
Symlinked subdirectories inside the root are still refused."
  (let* ((base (make-temp-file "vulpea-watch-symroot-" t))
         (real (expand-file-name "real" base))
         (sub (expand-file-name "sub" real))
         (loop (expand-file-name "loop" real))
         (link (expand-file-name "link" base))
         (vulpea-db-sync--watchers nil))
    (unwind-protect
        (progn
          (make-directory sub t)
          (make-symbolic-link real loop)
          (make-symbolic-link real link)
          (vulpea-db-sync--watch-directory link t)
          ;; Watches land on the resolved tree
          (should (assoc (file-truename link) vulpea-db-sync--watchers))
          (should (assoc (expand-file-name "sub" (file-truename link))
                         vulpea-db-sync--watchers))
          ;; Not on the link spelling
          (should-not (assoc link vulpea-db-sync--watchers))
          ;; Symlinked subdirectories are still skipped
          (should-not (assoc (expand-file-name "loop" (file-truename link))
                             vulpea-db-sync--watchers))
          (should (= 2 (length vulpea-db-sync--watchers))))
      (dolist (entry vulpea-db-sync--watchers)
        (ignore-errors (file-notify-rm-watch (cdr entry))))
      (when (file-directory-p base)
        (delete-directory base t)))))

(ert-deftest vulpea-db-sync-watch-directory-non-root-symlink-refused ()
  "A symlinked directory that is not a configured root gets no watch.

This is the path taken for directories discovered at runtime (a
`created' file-notify event): following them could loop."
  (let* ((base (make-temp-file "vulpea-watch-nonroot-" t))
         (real (expand-file-name "real" base))
         (link (expand-file-name "link" base))
         (vulpea-db-sync--watchers nil))
    (unwind-protect
        (progn
          (make-directory real)
          (make-symbolic-link real link)
          (vulpea-db-sync--watch-directory link)
          (should (null vulpea-db-sync--watchers)))
      (dolist (entry vulpea-db-sync--watchers)
        (ignore-errors (file-notify-rm-watch (cdr entry))))
      (when (file-directory-p base)
        (delete-directory base t)))))

(defun vulpea-db-sync-test--scan-async (dirs)
  "Run `vulpea-db-sync--scan-files-async' on DIRS and wait for the result."
  (let (result done)
    (vulpea-db-sync--scan-files-async
     dirs
     (lambda (files) (setq result files done t)))
    (let ((deadline (+ (float-time) 10)))
      (while (and (not done) (< (float-time) deadline))
        (accept-process-output nil 0.05)))
    (should done)
    result))

(ert-deftest vulpea-db-sync-fd-executable ()
  "fd is found under either name, fdfind first.

Debian and Ubuntu install fd as fdfind, because fd there is another
program (fdclone's file manager), so fdfind is the unambiguous name."
  (cl-flet ((lookup (tools)
              (cl-letf (((symbol-function 'executable-find)
                         (lambda (name &rest _) (cdr (assoc name tools)))))
                (vulpea-db-sync--fd-executable))))
    (should (equal (lookup '(("fd" . "/usr/bin/fd"))) "/usr/bin/fd"))
    (should (equal (lookup '(("fdfind" . "/usr/bin/fdfind")))
                   "/usr/bin/fdfind"))
    (should (equal (lookup '(("fd" . "/usr/bin/fd")
                             ("fdfind" . "/usr/bin/fdfind")))
                   "/usr/bin/fdfind"))
    (should-not (lookup nil))))

(ert-deftest vulpea-db-sync-scan-files-async-runs-fdfind ()
  "The scan runs fd under the name it is installed as."
  (let (command)
    (cl-letf (((symbol-function 'executable-find)
               (lambda (name &rest _)
                 (and (equal name "fdfind") "/usr/bin/fdfind")))
              ((symbol-function 'make-process)
               (lambda (&rest args)
                 (setq command (plist-get args :command))
                 nil)))
      (vulpea-db-sync--scan-files-async (list temporary-file-directory)
                                        #'ignore))
    (should (equal (car command) "/usr/bin/fdfind"))
    (should (member "--no-ignore" command))))

(ert-deftest vulpea-db-sync-scan-files-async-symlinked-root-find ()
  "The find fallback lists files under a symlinked root.

Plain `find LINK' examines the symlink itself and descends into
nothing, so the enable-time scan and the polling backend would both
see an empty directory."
  (let* ((base (make-temp-file "vulpea-scan-symroot-" t))
         (real (expand-file-name "real" base))
         (sub (expand-file-name "sub" real))
         (link (expand-file-name "link" base)))
    (unwind-protect
        (progn
          (make-directory sub t)
          (make-symbolic-link real link)
          (with-temp-file (expand-file-name "a.org" real) (insert "a"))
          (with-temp-file (expand-file-name "b.org" sub) (insert "b"))
          (let* ((orig (symbol-function 'executable-find))
                 (files
                  (cl-letf (((symbol-function 'executable-find)
                             (lambda (name &rest args)
                               (unless (member name '("fd" "fdfind"))
                                 (apply orig name args)))))
                    (vulpea-db-sync-test--scan-async (list link)))))
            (should (= 2 (length files)))
            ;; Paths keep the configured (link) spelling
            (should (seq-every-p
                     (lambda (f)
                       (string-prefix-p (file-name-as-directory link) f))
                     files))))
      (when (file-directory-p base)
        (delete-directory base t)))))

(ert-deftest vulpea-db-sync-scan-files-async-symlinked-root-fd ()
  "fd lists files under a symlinked root, keeping the link spelling."
  (skip-unless (executable-find "fd"))
  (let* ((base (make-temp-file "vulpea-scan-symroot-fd-" t))
         (real (expand-file-name "real" base))
         (link (expand-file-name "link" base)))
    (unwind-protect
        (progn
          (make-directory real)
          (make-symbolic-link real link)
          (with-temp-file (expand-file-name "a.org" real) (insert "a"))
          (let ((files (vulpea-db-sync-test--scan-async (list link))))
            (should (= 1 (length files)))
            (should (string-prefix-p (file-name-as-directory link)
                                     (car files)))))
      (when (file-directory-p base)
        (delete-directory base t)))))

(ert-deftest vulpea-db-sync-parse-scan-output ()
  "Scan output is split into tracked, normalized paths."
  (let ((vulpea-db-path-normalization 'nfc)
        (vulpea-db-extra-extensions nil))
    (should (equal (vulpea-db-sync--parse-scan-output "") nil))
    (should (equal (vulpea-db-sync--parse-scan-output "\n\n") nil))
    (should (equal (vulpea-db-sync--parse-scan-output
                    "/n/a.org\n/n/b.txt\n\n/n/.git/c.org\n/n/d.org")
                   '("/n/a.org" "/n/d.org")))
    (should (equal (vulpea-db-sync--parse-scan-output
                    (concat "/n/" (string ?я ?и #x0306 ?ц ?е) ".org\n"))
                   (list (concat "/n/" (string ?я ?й ?ц ?е) ".org"))))))

;; Output well past one pipe read (`read-process-output-max'), so the
;; process filter runs many times and paths straddle chunk boundaries.
(defun vulpea-db-sync-test--scan-many-files (use-fd)
  "Scan a tree of many files, with fd when USE-FD, else with find.
Checks that every path arrives intact and in NFC."
  (let* ((base (make-temp-file "vulpea-scan-many-" t))
         (nfc-name (concat (string ?я ?й ?ц ?е) ".org"))
         (vulpea-db-path-normalization 'nfc)
         expected)
    (unwind-protect
        (progn
          (dotimes (d 3)
            (let ((dir (expand-file-name (format "directory-%d" d) base)))
              (make-directory dir)
              (dotimes (i 700)
                (let ((file (expand-file-name
                             (format "%04d-a-reasonably-long-note-name.org" i)
                             dir)))
                  (write-region "" nil file nil 'silent)
                  (push file expected)))))
          ;; Stored decomposed on macOS, so fd and find print NFD bytes
          (let ((file (expand-file-name nfc-name base)))
            (write-region "" nil file nil 'silent)
            (push file expected))
          (write-region "" nil (expand-file-name "skipped.txt" base)
                        nil 'silent)
          (let* ((orig (symbol-function 'executable-find))
                 (files
                  (cl-letf (((symbol-function 'executable-find)
                             (lambda (name &rest args)
                               (unless (and (not use-fd)
                                            (member name '("fd" "fdfind")))
                                 (apply orig name args)))))
                    (vulpea-db-sync-test--scan-async (list base)))))
            (should (equal (sort (copy-sequence files) #'string<)
                           (sort (copy-sequence expected) #'string<)))
            (should (member (expand-file-name nfc-name base) files))))
      (when (file-directory-p base)
        (delete-directory base t)))))

(ert-deftest vulpea-db-sync-scan-files-async-many-files-find ()
  "The find fallback returns every path of a large listing, normalized."
  (vulpea-db-sync-test--scan-many-files nil))

(ert-deftest vulpea-db-sync-scan-files-async-many-files-fd ()
  "fd returns every path of a large listing, normalized."
  (skip-unless (executable-find "fd"))
  (vulpea-db-sync-test--scan-many-files t))

(ert-deftest vulpea-db-sync-enqueue-respells-truename-paths ()
  "A path reported under a configured root's truename is re-spelled.

fswatch on macOS resolves symlinks before reporting, and filenotify
watches the resolved directory, so events arrive spelled under the
truename while scans and the database use the configured name.  Keyed
as-is, the same file would live under two paths and note updates
would be dropped by INSERT OR IGNORE id conflicts."
  (let* ((base (make-temp-file "vulpea-enqueue-symroot-" t))
         (real (expand-file-name "real" base))
         (link (expand-file-name "link" base))
         (vulpea-db-sync-directories (list link))
         (vulpea-db-sync--queue nil)
         (vulpea-db-sync--queue-tail nil)
         (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
         (vulpea-db-sync--timer nil))
    (unwind-protect
        (progn
          (make-directory real)
          (make-symbolic-link real link)
          ;; Reported under the truename: re-spelled to the configured name
          (vulpea-db-sync--enqueue
           (expand-file-name "note.org" (file-truename link)))
          (should (equal (caar vulpea-db-sync--queue)
                         (expand-file-name "note.org" link)))
          ;; Already under the configured name: unchanged, and deduplicated
          ;; against the re-spelled entry
          (vulpea-db-sync--enqueue (expand-file-name "note.org" link))
          (should (= 1 (length vulpea-db-sync--queue))))
      (when (file-directory-p base)
        (delete-directory base t)))))

(ert-deftest vulpea-db-sync-handle-removed-respells-truename-paths ()
  "Removal reported under a configured root's truename hits the DB row."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((base (make-temp-file "vulpea-removed-symroot-" t))
           (real (expand-file-name "real" base))
           (link (expand-file-name "link" base))
           (vulpea-db-sync-directories nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (make-directory real)
            (make-symbolic-link real link)
            (with-temp-file (expand-file-name "note.org" real)
              (insert ":PROPERTIES:\n:ID: symroot-removed\n:END:\n#+TITLE: Note\n"))
            ;; Indexed under the configured (link) spelling
            (vulpea-db-update-file (expand-file-name "note.org" link))
            (should (vulpea-db-get-by-id "symroot-removed"))
            (setq vulpea-db-sync-directories (list link))
            ;; Removal arrives spelled under the truename
            (delete-file (expand-file-name "note.org" real))
            (vulpea-db-sync--handle-removed-file
             (expand-file-name "note.org" (file-truename link)))
            (should-not (vulpea-db-get-by-id "symroot-removed")))
        (when (file-directory-p base)
          (delete-directory base t))))))

;;; File notification tests

(ert-deftest vulpea-db-sync-file-notify-deleted-removes-note ()
  "Deleting a watched file removes it from the database immediately."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: deleted-id\n:END:\n#+TITLE: Delete Me\n"))
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--timer nil))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (should (emacsql (vulpea-db)
                             [:select path :from files :where (= path $s1)]
                             path))
            (delete-file path)
            (vulpea-db-sync--file-notify-callback
             (list nil 'deleted path))
            (should (null (emacsql (vulpea-db)
                                   [:select * :from notes
                                    :where (= path $s1)]
                                   path)))
            (should (null (emacsql (vulpea-db)
                                   [:select path :from files
                                    :where (= path $s1)]
                                   path)))
            (should (null vulpea-db-sync--queue)))
        (when (file-exists-p path)
          (delete-file path))))))

(ert-deftest vulpea-db-sync-file-notify-renamed-handles-paths ()
  "Renaming a file removes the old record and enqueues the new path."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: rename-id\n:END:\n#+TITLE: Rename Me\n"))
           (new-path (concat (file-name-sans-extension path) "-renamed.org"))
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--timer nil))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (rename-file path new-path t)
            (vulpea-db-sync--file-notify-callback
             (list nil 'renamed path new-path))
            (should (null (emacsql (vulpea-db)
                                   [:select * :from notes
                                    :where (= path $s1)]
                                   path)))
            (should (= (length vulpea-db-sync--queue) 1))
            (should (equal (caar vulpea-db-sync--queue) new-path)))
        (when (file-exists-p path)
          (delete-file path))
        (when (file-exists-p new-path)
          (delete-file new-path))))))

(ert-deftest vulpea-db-sync-fswatch-removed-cleans-db ()
  "fswatch removal events should purge deleted notes."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: fswatch-delete\n:END:\n#+TITLE: Remove via fswatch\n"))
           (vulpea-db-sync-directories (list temporary-file-directory))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (should (vulpea-db-get-by-id "fswatch-delete"))
            (delete-file path)
            (vulpea-db-sync--fswatch-filter nil (format "%s|||Removed\n" path))
            (should-not (vulpea-db-get-by-id "fswatch-delete")))
        (when (file-exists-p path)
          (delete-file path))))))

(ert-deftest vulpea-db-sync-file-notify-watches-new-directories ()
  "Creating a new subdirectory starts a watcher so new files are indexed."
  (vulpea-test--with-temp-db
    (let ((root (make-temp-file "vulpea-sync-root-" t))
          (vulpea-db-sync-directories nil)
          (vulpea-db-sync--watchers nil)
          (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (setq vulpea-db-sync-directories (list root))
            (vulpea-db-sync--watch-directory root)
            (let* ((subdir (expand-file-name "projects" root))
                   (file (expand-file-name "note.org" subdir)))
              ;; Directory is created outside watcher recursion, then event arrives.
              (make-directory subdir t)
              (vulpea-db-sync--file-notify-callback
               (list nil 'created subdir))
              ;; Drop existing watchers to ensure call added the directory.
              (let ((found (assoc subdir vulpea-db-sync--watchers)))
                (should found))
              (with-temp-file file
                (insert ":PROPERTIES:\n:ID: new-dir-note\n:END:\n#+TITLE: Dir Note\n"))
              (vulpea-db-sync--enqueue file)
              (should (= (length vulpea-db-sync--queue) 1))
              (should (equal (caar vulpea-db-sync--queue) file))))
        ;; The watches are real and the watcher list is let-bound, so
        ;; remove them before this scope (and the directories) go away.
        ;; A leaked watch on a deleted directory lives on for the rest
        ;; of the session, and on Emacs 30 its stale state starves
        ;; sentinel delivery for every later asynchronous process.
        (dolist (entry vulpea-db-sync--watchers)
          (ignore-errors (file-notify-rm-watch (cdr entry))))
        (when (file-directory-p root)
          (delete-directory root t))))))

(ert-deftest vulpea-db-sync-file-notify-stopped-prunes-watcher ()
  "A stopped watch is pruned from the watcher table.

File-notify delivers `stopped' when a watched directory is deleted
or its volume is unmounted.  Keeping the entry would leave a dead
descriptor behind for `vulpea-db-sync--stop' to trip over.

The entry is matched by descriptor with `equal' (inotify
descriptors are conses, and the event carries a fresh copy) and by
the watched path: on Emacs 31 the event is delivered
asynchronously, so a late `stopped' for a descriptor the backend
has since reused must not drop the newer watch."
  (let ((vulpea-db-sync--watchers
         (list (cons "/vulpea-fake/root" (cons 'kq 1))
               (cons "/vulpea-fake/root/sub" (cons 'kq 2)))))
    ;; Same descriptor, different path: stale event for a reused
    ;; descriptor.  Nothing may be pruned.
    (vulpea-db-sync--file-notify-callback
     (list (cons 'kq 2) 'stopped "/vulpea-fake/gone"))
    (should (= 2 (length vulpea-db-sync--watchers)))
    ;; Fresh `equal' (not `eq') descriptor with the matching path.
    (vulpea-db-sync--file-notify-callback
     (list (cons 'kq 2) 'stopped "/vulpea-fake/root/sub"))
    (should (equal vulpea-db-sync--watchers
                   (list (cons "/vulpea-fake/root" (cons 'kq 1)))))))

(ert-deftest vulpea-db-sync-file-notify-deleted-directory-prunes-watchers ()
  "Deleting a watched directory prunes it and every child watch.

The event arrives on the parent directory's watch; the deleted
directory no longer exists on disk, so only the watcher table can
identify it as a directory.  Descriptors under it may already be
dead, which must not signal."
  (let ((vulpea-db-sync--watchers
         (list (cons "/vulpea-fake/root" 'desc-root)
               (cons "/vulpea-fake/root/sub" 'desc-sub)
               (cons "/vulpea-fake/root/sub/inner" 'desc-inner)
               (cons "/vulpea-fake/root/sub-other" 'desc-other))))
    (vulpea-db-sync--file-notify-callback
     (list 'desc-root 'deleted "/vulpea-fake/root/sub"))
    (should-not (assoc "/vulpea-fake/root/sub" vulpea-db-sync--watchers))
    (should-not (assoc "/vulpea-fake/root/sub/inner" vulpea-db-sync--watchers))
    ;; A sibling that merely shares the name prefix is not a child.
    (should (assoc "/vulpea-fake/root/sub-other" vulpea-db-sync--watchers))
    (should (assoc "/vulpea-fake/root" vulpea-db-sync--watchers))))

(ert-deftest vulpea-db-sync-stop-survives-stale-watch-descriptors ()
  "One stale descriptor must not abort removal of remaining watches.

A watch whose directory was deleted or unmounted has a dead
descriptor; `file-notify-rm-watch' on it can signal, and the other
watches still have to be removed."
  (let ((vulpea-db-sync--watchers
         (list (cons "/vulpea-fake/dead" 'desc-dead)
               (cons "/vulpea-fake/live" 'desc-live)))
        (vulpea-db-sync--timer nil)
        (vulpea-db-sync--idle-timer nil)
        (vulpea-db-sync--queue nil)
        (vulpea-db-sync--queue-tail nil)
        (removed nil))
    (cl-letf (((symbol-function 'file-notify-rm-watch)
               (lambda (descriptor)
                 (when (eq descriptor 'desc-dead)
                   (error "Stale watch descriptor"))
                 (push descriptor removed))))
      (vulpea-db-sync--stop))
    (should (memq 'desc-live removed))
    (should (null vulpea-db-sync--watchers))))

(ert-deftest vulpea-db-sync-polling-detects-deletions ()
  "Polling fallback removes files that disappear outside Emacs."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-poll-dir-" t))
           (file (expand-file-name "note.org" dir))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--file-attributes (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert ":PROPERTIES:\n:ID: poll-delete\n:END:\n#+TITLE: Remove via poll\n"))
            (vulpea-db)
            (vulpea-db-update-file file)
            (should (vulpea-db-get-by-id "poll-delete"))
            (puthash file (file-attribute-modification-time (file-attributes file))
                     vulpea-db-sync--file-attributes)
            (delete-file file)
            (vulpea-db-sync--check-external-changes-with-files
             (vulpea-db-sync--list-org-files dir))
            (should-not (vulpea-db-get-by-id "poll-delete")))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-polling-detects-new-files ()
  "Polling detects externally created files."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-poll-new-" t))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--file-attributes (make-hash-table :test 'equal))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (vulpea-db)
            ;; Initialize cache with empty directory
            (vulpea-db-sync--update-file-attributes-cache)
            (should (= 0 (hash-table-count vulpea-db-sync--file-attributes)))

            ;; Create a new file externally
            (let ((file (expand-file-name "new-note.org" dir)))
              (with-temp-file file
                (insert ":PROPERTIES:\n:ID: new-file\n:END:\n#+TITLE: New File\n"))

              ;; Check for external changes
              (vulpea-db-sync--check-external-changes-with-files
               (vulpea-db-sync--list-org-files dir))

              ;; File should be queued for sync
              (should (assoc file vulpea-db-sync--queue))
              ;; File should be in cache now
              (should (gethash file vulpea-db-sync--file-attributes))))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-polling-detects-directory-deletion ()
  "Polling removes all files when directory is deleted."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-poll-dirdelete-" t))
           (subdir (expand-file-name "subdir" dir))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--file-attributes (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (make-directory subdir t)
            ;; Create files in subdir
            (let ((file1 (expand-file-name "note1.org" subdir))
                  (file2 (expand-file-name "note2.org" subdir)))
              (with-temp-file file1
                (insert ":PROPERTIES:\n:ID: dir-del-1\n:END:\n#+TITLE: Note 1\n"))
              (with-temp-file file2
                (insert ":PROPERTIES:\n:ID: dir-del-2\n:END:\n#+TITLE: Note 2\n"))

              (vulpea-db)
              (vulpea-db-update-file file1)
              (vulpea-db-update-file file2)
              (should (vulpea-db-get-by-id "dir-del-1"))
              (should (vulpea-db-get-by-id "dir-del-2"))

              ;; Initialize cache
              (vulpea-db-sync--update-file-attributes-cache)
              (should (gethash file1 vulpea-db-sync--file-attributes))
              (should (gethash file2 vulpea-db-sync--file-attributes))

              ;; Delete the subdirectory
              (delete-directory subdir t)

              ;; Check for external changes
              (vulpea-db-sync--check-external-changes-with-files
               (vulpea-db-sync--list-org-files dir))

              ;; Both files should be removed from database
              (should-not (vulpea-db-get-by-id "dir-del-1"))
              (should-not (vulpea-db-get-by-id "dir-del-2"))
              ;; Both should be removed from cache
              (should-not (gethash file1 vulpea-db-sync--file-attributes))
              (should-not (gethash file2 vulpea-db-sync--file-attributes))))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-polling-handles-directory-rename ()
  "Polling handles directory rename (old files removed, new files added)."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-poll-dirrename-" t))
           (subdir (expand-file-name "old-name" dir))
           (newdir (expand-file-name "new-name" dir))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--file-attributes (make-hash-table :test 'equal))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (make-directory subdir t)
            (let ((file (expand-file-name "note.org" subdir)))
              (with-temp-file file
                (insert ":PROPERTIES:\n:ID: dir-rename\n:END:\n#+TITLE: Note\n"))

              (vulpea-db)
              (vulpea-db-update-file file)
              (should (vulpea-db-get-by-id "dir-rename"))

              ;; Initialize cache
              (vulpea-db-sync--update-file-attributes-cache)
              (should (gethash file vulpea-db-sync--file-attributes))

              ;; Rename directory
              (rename-file subdir newdir)
              (let ((new-file (expand-file-name "note.org" newdir)))

                ;; Check for external changes
                (vulpea-db-sync--check-external-changes-with-files
                 (vulpea-db-sync--list-org-files dir))

                ;; Old file should be removed from database
                (should-not (emacsql (vulpea-db)
                                     [:select * :from files :where (= path $s1)]
                                     file))
                ;; Old file should be removed from cache
                (should-not (gethash file vulpea-db-sync--file-attributes))
                ;; New file should be in cache and queued
                (should (gethash new-file vulpea-db-sync--file-attributes))
                (should (assoc new-file vulpea-db-sync--queue)))))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

;;; fswatch event handling tests

(ert-deftest vulpea-db-sync-fswatch-renamed-event-removes-file ()
  "fswatch Renamed event removes files that no longer exist (e.g., moved to trash)."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: fswatch-trash\n:END:\n#+TITLE: Trash Me\n"))
           (vulpea-db-sync-directories (list temporary-file-directory))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (should (vulpea-db-get-by-id "fswatch-trash"))
            ;; Delete file (simulates move to trash)
            (delete-file path)
            ;; fswatch sends Renamed event when file is moved to trash
            (vulpea-db-sync--fswatch-filter nil (format "%s|||Renamed\n" path))
            ;; File should be removed from database (because file-exists-p is false)
            (should-not (vulpea-db-get-by-id "fswatch-trash")))
        (when (file-exists-p path)
          (delete-file path))))))

(ert-deftest vulpea-db-sync-fswatch-directory-removal ()
  "fswatch directory removal removes all files under that directory."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-fswatch-dirremove-" t))
           (file1 (expand-file-name "note1.org" dir))
           (file2 (expand-file-name "note2.org" dir))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (with-temp-file file1
              (insert ":PROPERTIES:\n:ID: fswatch-dir-1\n:END:\n#+TITLE: Note 1\n"))
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: fswatch-dir-2\n:END:\n#+TITLE: Note 2\n"))

            (vulpea-db)
            (vulpea-db-update-file file1)
            (vulpea-db-update-file file2)
            (should (vulpea-db-get-by-id "fswatch-dir-1"))
            (should (vulpea-db-get-by-id "fswatch-dir-2"))

            ;; Delete directory
            (delete-directory dir t)

            ;; fswatch sends Removed event for directory
            (vulpea-db-sync--fswatch-filter nil (format "%s/|||Removed\n" dir))

            ;; Both files should be removed from database
            (should-not (vulpea-db-get-by-id "fswatch-dir-1"))
            (should-not (vulpea-db-get-by-id "fswatch-dir-2")))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-fswatch-file-not-exists-fallback ()
  "fswatch handles files that no longer exist via file-exists-p check."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((path (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: fswatch-noexist\n:END:\n#+TITLE: Gone\n"))
           (vulpea-db-sync-directories (list temporary-file-directory))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (vulpea-db-update-file path)
            (should (vulpea-db-get-by-id "fswatch-noexist"))
            ;; Delete file
            (delete-file path)
            ;; fswatch sends Updated event (not Removed), but file doesn't exist
            (vulpea-db-sync--fswatch-filter nil (format "%s|||Updated\n" path))
            ;; File should be removed due to file-exists-p check
            (should-not (vulpea-db-get-by-id "fswatch-noexist")))
        (when (file-exists-p path)
          (delete-file path))))))

(ert-deftest vulpea-db-sync-fswatch-multiple-events ()
  "fswatch handles multiple events in single output."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-fswatch-multi-" t))
           (file1 (expand-file-name "note1.org" dir))
           (file2 (expand-file-name "note2.org" dir))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (with-temp-file file1
              (insert ":PROPERTIES:\n:ID: multi-1\n:END:\n#+TITLE: Note 1\n"))
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: multi-2\n:END:\n#+TITLE: Note 2\n"))

            (vulpea-db)
            (vulpea-db-update-file file1)
            (vulpea-db-update-file file2)

            ;; Delete both files
            (delete-file file1)
            (delete-file file2)

            ;; fswatch sends multiple events in single output
            (vulpea-db-sync--fswatch-filter
             nil
             (format "%s|||Removed\n%s|||Removed\n" file1 file2))

            ;; Both files should be removed
            (should-not (vulpea-db-get-by-id "multi-1"))
            (should-not (vulpea-db-get-by-id "multi-2")))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-fswatch-directory-created-scans ()
  "fswatch Created event for directory scans for org files inside."
  (vulpea-test--with-temp-db
    (let* ((root (make-temp-file "vulpea-fswatch-newdir-" t))
           (subdir (expand-file-name "newdir" root))
           (vulpea-db-sync-directories (list root))
           (vulpea-db-sync--queue nil))
      (unwind-protect
          (progn
            (vulpea-db)
            ;; Create directory with org file
            (make-directory subdir t)
            (let ((file (expand-file-name "note.org" subdir)))
              (with-temp-file file
                (insert ":PROPERTIES:\n:ID: newdir-note\n:END:\n#+TITLE: New Dir Note\n"))

              ;; fswatch sends Created event for directory
              (vulpea-db-sync--fswatch-filter nil (format "%s|||Created\n" subdir))

              ;; File inside should be queued
              (should (assoc file vulpea-db-sync--queue))))
        (when (file-directory-p root)
          (delete-directory root t))))))

;;; Hidden Directory Filtering Tests

(ert-deftest vulpea-db-sync-org-file-p-excludes-hidden-directories ()
  "Test that org-file-p excludes files in hidden directories."
  ;; Regular files should pass
  (should (vulpea-db-sync--org-file-p "/path/to/note.org"))
  (should (vulpea-db-sync--org-file-p "/path/to/subdir/note.org"))

  ;; Files in hidden directories should fail
  (should-not (vulpea-db-sync--org-file-p "/path/.hidden/note.org"))
  (should-not (vulpea-db-sync--org-file-p "/path/to/.archive/note.org"))
  (should-not (vulpea-db-sync--org-file-p "/path/.git/config.org"))
  (should-not (vulpea-db-sync--org-file-p "/.hidden/note.org"))

  ;; Non-org files should fail
  (should-not (vulpea-db-sync--org-file-p "/path/to/note.txt"))
  (should-not (vulpea-db-sync--org-file-p "/path/to/note.org.bak"))

  ;; Nil should fail
  (should-not (vulpea-db-sync--org-file-p nil)))

(ert-deftest vulpea-db-sync-list-org-files-excludes-hidden ()
  "Test that list-org-files excludes files in hidden directories."
  (let* ((dir (make-temp-file "vulpea-test-hidden-" t))
         (visible-file (expand-file-name "note.org" dir))
         (hidden-dir (expand-file-name ".hidden" dir))
         (hidden-file (expand-file-name "secret.org" hidden-dir)))
    (unwind-protect
        (progn
          ;; Create visible file
          (with-temp-file visible-file
            (insert "visible"))

          ;; Create hidden directory and file
          (make-directory hidden-dir t)
          (with-temp-file hidden-file
            (insert "hidden"))

          ;; List should only include visible file
          (let ((files (vulpea-db-sync--list-org-files dir)))
            (should (= 1 (length files)))
            (should (member visible-file files))
            (should-not (member hidden-file files))))
      (when (file-directory-p dir)
        (delete-directory dir t)))))

(ert-deftest vulpea-db-sync-update-directory-excludes-hidden ()
  "Test that update-directory excludes files in hidden directories."
  (vulpea-test--with-temp-db
    (let* ((dir (make-temp-file "vulpea-test-hidden-sync-" t))
           (visible-file (expand-file-name "visible.org" dir))
           (hidden-dir (expand-file-name ".archive" dir))
           (hidden-file (expand-file-name "archived.org" hidden-dir))
           (vulpea-db-autosync-mode nil))
      (unwind-protect
          (progn
            ;; Create visible file
            (with-temp-file visible-file
              (insert ":PROPERTIES:\n:ID: visible-id\n:END:\n#+TITLE: Visible\n"))

            ;; Create hidden directory and file
            (make-directory hidden-dir t)
            (with-temp-file hidden-file
              (insert ":PROPERTIES:\n:ID: hidden-id\n:END:\n#+TITLE: Hidden\n"))

            ;; Sync directory
            (vulpea-db)
            (vulpea-db-sync-update-directory dir)

            ;; Only visible file should be in database
            (should (vulpea-db-get-by-id "visible-id"))
            (should-not (vulpea-db-get-by-id "hidden-id")))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

;;; File Removal Tests

(ert-deftest vulpea-db-sync-handle-removed-file-directory-prefix ()
  "Handle removed file correctly cleans up directory prefix matches."
  (vulpea-test--with-temp-db
    (let* ((dir "/tmp/vulpea-test-dir")
           (file1 (concat dir "/note1.org"))
           (file2 (concat dir "/subdir/note2.org")))
      (vulpea-db)
      ;; Manually insert files into database
      (emacsql (vulpea-db)
               [:insert :into files :values $v1]
               (vector file1 "hash1" 12345 100))
      (emacsql (vulpea-db)
               [:insert :into files :values $v1]
               (vector file2 "hash2" 12346 100))

      ;; Verify files are in database
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file1))
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file2))

      ;; Remove directory
      (vulpea-db-sync--handle-removed-file dir)

      ;; Both files should be removed
      (should-not (emacsql (vulpea-db)
                           [:select path :from files :where (= path $s1)]
                           file1))
      (should-not (emacsql (vulpea-db)
                           [:select path :from files :where (= path $s1)]
                           file2)))))

(ert-deftest vulpea-db-sync-handle-removed-file-special-chars ()
  "Handle removed file with GLOB special characters in path."
  (vulpea-test--with-temp-db
    ;; Test paths with GLOB wildcards: *, ?, [
    (let* ((dir-with-star "/tmp/vulpea*test")
           (dir-with-question "/tmp/vulpea?test")
           (dir-with-bracket "/tmp/vulpea[1]test")
           (file-star (concat dir-with-star "/note.org"))
           (file-question (concat dir-with-question "/note.org"))
           (file-bracket (concat dir-with-bracket "/note.org"))
           ;; File that should NOT be matched by wildcards
           (file-similar "/tmp/vulpeaXtest/note.org"))
      (vulpea-db)
      ;; Insert all files
      (dolist (file (list file-star file-question file-bracket file-similar))
        (emacsql (vulpea-db)
                 [:insert :into files :values $v1]
                 (vector file "hash" 12345 100)))

      ;; Remove directory with * - should only remove that specific dir
      (vulpea-db-sync--handle-removed-file dir-with-star)
      (should-not (emacsql (vulpea-db)
                           [:select path :from files :where (= path $s1)]
                           file-star))
      ;; Other files should still exist
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file-question))
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file-bracket))
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file-similar))

      ;; Remove directory with ? - should only remove that specific dir
      (vulpea-db-sync--handle-removed-file dir-with-question)
      (should-not (emacsql (vulpea-db)
                           [:select path :from files :where (= path $s1)]
                           file-question))
      ;; Remaining files should still exist
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file-bracket))
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file-similar))

      ;; Remove directory with [] - should only remove that specific dir
      (vulpea-db-sync--handle-removed-file dir-with-bracket)
      (should-not (emacsql (vulpea-db)
                           [:select path :from files :where (= path $s1)]
                           file-bracket))
      ;; Similar file should still exist (wasn't matched by wildcards)
      (should (emacsql (vulpea-db)
                       [:select path :from files :where (= path $s1)]
                       file-similar)))))

;;; Extra Extensions Tests

;;; FSWatch Path Validation Tests

(ert-deftest vulpea-db-sync-fswatch-path-valid-p-absolute ()
  "Test fswatch path validation with absolute directories."
  (let ((vulpea-db-sync-directories (list "/tmp/notes")))
    (should (vulpea-db-sync--fswatch-path-valid-p "/tmp/notes/file.org"))
    (should (vulpea-db-sync--fswatch-path-valid-p "/tmp/notes/sub/file.org"))
    (should-not (vulpea-db-sync--fswatch-path-valid-p "/tmp/other/file.org"))
    (should-not (vulpea-db-sync--fswatch-path-valid-p nil))))

(ert-deftest vulpea-db-sync-fswatch-path-valid-p-tilde ()
  "Test fswatch path validation with tilde (relative) directories."
  (let ((vulpea-db-sync-directories (list "~/notes")))
    ;; fswatch reports absolute paths - must match expanded tilde
    (should (vulpea-db-sync--fswatch-path-valid-p
             (expand-file-name "notes/file.org" "~")))
    (should-not (vulpea-db-sync--fswatch-path-valid-p "/other/file.org"))))

;;; Extra Extensions Tests

(ert-deftest vulpea-db-sync-org-file-p-extra-extensions ()
  "Test org-file-p recognizes extra extensions."
  (let ((vulpea-db-extra-extensions '(".org.age" ".org.gpg")))
    (should (vulpea-db-sync--org-file-p "/tmp/note.org"))
    (should (vulpea-db-sync--org-file-p "/tmp/note.org.age"))
    (should (vulpea-db-sync--org-file-p "/tmp/note.org.gpg"))
    (should-not (vulpea-db-sync--org-file-p "/tmp/note.txt"))
    (should-not (vulpea-db-sync--org-file-p "/tmp/.hidden/note.org.age"))))

(ert-deftest vulpea-db-sync-org-file-p-default-rejects-extra ()
  "Test org-file-p rejects extra extensions when not configured."
  (let ((vulpea-db-extra-extensions nil))
    (should (vulpea-db-sync--org-file-p "/tmp/note.org"))
    (should-not (vulpea-db-sync--org-file-p "/tmp/note.org.age"))
    (should-not (vulpea-db-sync--org-file-p "/tmp/note.org.gpg"))))

(ert-deftest vulpea-db-sync-list-org-files-extra-extensions ()
  "Test list-org-files finds files with extra extensions."
  (let* ((dir (make-temp-file "vulpea-test-ext-" t))
         (vulpea-db-extra-extensions '(".org.age")))
    (unwind-protect
        (progn
          (write-region "" nil (expand-file-name "a.org" dir))
          (write-region "" nil (expand-file-name "b.org.age" dir))
          (write-region "" nil (expand-file-name "c.txt" dir))
          (let ((files (vulpea-db-sync--list-org-files dir)))
            (should (= 2 (length files)))
            (should (seq-some (lambda (f) (string-suffix-p "a.org" f)) files))
            (should (seq-some (lambda (f) (string-suffix-p "b.org.age" f)) files))))
      (delete-directory dir t))))

;;; Verbosity Tests

(ert-deftest vulpea-db-sync-message-verbose-emits ()
  "Test that `vulpea-db-sync--message' emits when verbose is non-nil."
  (let ((vulpea-db-sync-verbose t)
        (calls nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) calls))))
      (vulpea-db-sync--message "Vulpea: hello %d" 1))
    (should (equal calls '("Vulpea: hello 1")))))

(ert-deftest vulpea-db-sync-message-silent-suppresses ()
  "Test that `vulpea-db-sync--message' is silent when verbose is nil."
  (let ((vulpea-db-sync-verbose nil)
        (calls nil))
    (cl-letf (((symbol-function 'message)
               (lambda (fmt &rest args)
                 (push (apply #'format fmt args) calls))))
      (vulpea-db-sync--message "Vulpea: hello %d" 1))
    (should-not calls)))

;;; Completion Messages

(defmacro vulpea-db-sync-test--with-fresh-queue (&rest body)
  "Run BODY with an empty sync queue and no sync in progress.
Status messages are on, as by default."
  (declare (indent 0))
  `(let ((vulpea-db-sync-verbose t)
         (vulpea-db-sync--queue nil)
         (vulpea-db-sync--queue-tail nil)
         (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
         (vulpea-db-sync--force-set (make-hash-table :test 'equal))
         (vulpea-db-sync--timer nil)
         (vulpea-db-sync--processing nil)
         (vulpea-db-sync--queue-total 0)
         (vulpea-db-sync--processed-total 0)
         (vulpea-db-sync--updated-total 0)
         (vulpea-db-sync--failed-total 0)
         (vulpea-db-sync--sync-start-time nil)
         (vulpea-db-sync--async-dispatched 0)
         (vulpea-db-sync--async-applied 0)
         (vulpea-db-sync--async-unchanged 0)
         (vulpea-db-sync--async-failed 0)
         (vulpea-db-sync--async-completed 0)
         (vulpea-db-sync--async-start-time nil)
         (vulpea-db-sync--not-indexed (make-hash-table :test 'equal))
         (vulpea-db-sync--announced nil))
     (unwind-protect
         (progn ,@body)
       (when vulpea-db-sync--timer
         (cancel-timer vulpea-db-sync--timer)))))

(defun vulpea-db-sync-test--status-lines (fn)
  "Call FN and return the Vulpea status lines it showed, oldest first."
  (let (lines)
    (cl-letf (((symbol-function 'message)
               (lambda (format-string &rest args)
                 (when format-string
                   (let ((text (apply #'format format-string args)))
                     (when (string-prefix-p "Vulpea:" text)
                       (push text lines))
                     text)))))
      (funcall fn))
    (nreverse lines)))

(ert-deftest vulpea-db-sync-single-file-sync-is-silent ()
  "Syncing one file shows neither a start nor a completion line.
A save queues its file, and a summary a moment later would replace
whatever the command that saved it just showed."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-quiet-" t))
             (path (car (vulpea-db-sync-test--make-org-files dir 1)))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction nil))
        (unwind-protect
            (progn
              (vulpea-db-sync--enqueue path)
              (should-not (vulpea-db-sync-test--status-lines
                           #'vulpea-db-sync--process-queue))
              (should (vulpea-db-get-by-id "window-0"))
              (should-not vulpea-db-sync--announced))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-multi-file-sync-reports-start-and-completion ()
  "A sync of several files is announced and reports its completion.
The sync spans two batches; the summary comes once, after the last."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-loud-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 3))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction nil)
             (vulpea-db-sync-batch-size 2))
        (unwind-protect
            (progn
              (dolist (path paths)
                (vulpea-db-sync--enqueue path))
              (should (equal (vulpea-db-sync-test--status-lines
                              #'vulpea-db-sync--process-queue)
                             '("Vulpea: Syncing 3 files...")))
              (let ((lines (vulpea-db-sync-test--status-lines
                            #'vulpea-db-sync--process-queue)))
                (should (= 1 (length lines)))
                (should (string-prefix-p
                         "Vulpea: Sync complete - 3 files (3 updated, 0 unchanged"
                         (car lines))))
              (should-not vulpea-db-sync--queue)
              (should-not vulpea-db-sync--announced))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-single-file-background-sync-is-silent ()
  "With async extraction, one saved file is silent through landing."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-quiet-async-" t))
             (path (car (vulpea-db-sync-test--make-org-files dir 1)))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction t)
             (vulpea-db-async-extraction-threshold nil)
             (dispatched nil))
        (unwind-protect
            (cl-letf (((symbol-function 'vulpea-db-worker-request)
                       (lambda (path &optional _force)
                         (push path dispatched)))
                      ((symbol-function 'vulpea-db-worker-refresh-if-changed)
                       #'ignore)
                      ((symbol-function 'vulpea-db-worker-free-slots)
                       (lambda () 100)))
              (vulpea-db-sync--enqueue path)
              (should-not
               (vulpea-db-sync-test--status-lines
                (lambda ()
                  (vulpea-db-sync--process-queue)
                  (should (= 1 (length dispatched)))
                  (vulpea-db-sync--worker-done (car dispatched) 'applied 1))))
              (should (zerop vulpea-db-sync--async-dispatched))
              (should (zerop vulpea-db-sync--async-applied))
              (should-not vulpea-db-sync--announced))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-announced-sync-survives-worker-catching-up ()
  "An announced sync still reports when the worker finishes early.
A scan sends only the changed files to the worker, and the worker
can finish them while the queue still holds the rest of the scan.
That must not end the announced sync: the queue's summary and the
worker's later ones still show, and the sync ends after both."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-catch-up-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 4))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction t)
             (vulpea-db-async-extraction-threshold nil)
             (vulpea-db-sync-batch-size 2)
             (dispatched nil))
        (unwind-protect
            (cl-letf (((symbol-function 'vulpea-db-worker-request)
                       (lambda (path &optional _force)
                         (push path dispatched)))
                      ((symbol-function 'vulpea-db-worker-refresh-if-changed)
                       #'ignore)
                      ((symbol-function 'vulpea-db-worker-free-slots)
                       (lambda () 100))
                      ((symbol-function 'vulpea-db-sync--register-org-ids-for)
                       #'ignore))
              ;; The first and the last note are indexed already, so
              ;; each batch has one unchanged file and one for the worker
              (vulpea-db-update-file (nth 0 paths))
              (vulpea-db-update-file (nth 3 paths))
              (dolist (path paths)
                (vulpea-db-sync--enqueue path))
              (let ((lines
                     (vulpea-db-sync-test--status-lines
                      (lambda ()
                        (vulpea-db-sync--process-queue)
                        ;; The worker is done before the next batch
                        (vulpea-db-sync--worker-done (car dispatched) 'applied 1)
                        (should vulpea-db-sync--queue)
                        (vulpea-db-sync--process-queue)
                        (should-not vulpea-db-sync--queue)
                        (should vulpea-db-sync--announced)
                        (vulpea-db-sync--worker-done (car dispatched) 'applied 1)))))
                (should (= 2 (length dispatched)))
                (should (equal (car lines) "Vulpea: Syncing 4 files..."))
                (should (seq-find
                         (lambda (line)
                           (string-prefix-p
                            "Vulpea: Sync complete - 2 files (0 updated, 2 unchanged"
                            line))
                         lines))
                (should (string-prefix-p
                         "Vulpea: background sync complete - 1 file (1 updated"
                         (car (last lines)))))
              (should-not vulpea-db-sync--announced))
          (delete-directory dir t))))))

;;; Failed files in the summary (issue #498)

(defmacro vulpea-db-sync-test--with-broken-files (names &rest body)
  "Run BODY with indexing failing for files whose name is in NAMES.
WARNINGS is bound to the warnings shown so far, newest first."
  (declare (indent 1))
  ;; Loaded first: its autoload would replace the stub below
  (require 'warnings)
  `(let ((warnings nil)
         (update (symbol-function 'vulpea-db-update-file)))
     (cl-letf (((symbol-function 'vulpea-db-update-file)
                (lambda (path &rest args)
                  (if (member (file-name-nondirectory path) ,names)
                      (error "Broken")
                    (apply update path args))))
               ((symbol-function 'display-warning)
                (lambda (_type text &rest _) (push text warnings))))
       ,@body)))

(ert-deftest vulpea-db-sync-summary-counts-failed-files ()
  "Files that fail to index are in the summary and in one warning.
The sync spans two batches with a failure in each."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-failed-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 4))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction nil)
             (vulpea-db-sync-batch-size 2))
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files
                '("note-000.org" "note-003.org")
              (dolist (path paths)
                (vulpea-db-sync--enqueue path 'force))
              (let ((lines (vulpea-db-sync-test--status-lines
                            (lambda ()
                              (vulpea-db-sync--process-queue)
                              (vulpea-db-sync--process-queue)))))
                (should (string-prefix-p
                         "Vulpea: Sync complete - 4 files (2 updated, 0 unchanged, 2 failed"
                         (car (last lines)))))
              (should (= 1 (length warnings)))
              (should (string-prefix-p "2 files could not be indexed"
                                       (car warnings)))
              (should (hash-table-empty-p vulpea-db-sync--not-indexed)))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-summary-shown-when-every-file-fails ()
  "A sync that indexed nothing still ends with a summary."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-all-failed-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 2))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction nil))
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files
                '("note-000.org" "note-001.org")
              (dolist (path paths)
                (vulpea-db-sync--enqueue path 'force))
              (should (string-prefix-p
                       "Vulpea: Sync complete - 2 files (0 updated, 0 unchanged, 2 failed"
                       (car (last (vulpea-db-sync-test--status-lines
                                   #'vulpea-db-sync--process-queue)))))
              (should (= 1 (length warnings))))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-single-failed-file-does-not-warn ()
  "A failed save shows its error only, and is not counted later."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-failed-save-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 1))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction nil))
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files '("note-000.org")
              (vulpea-db-sync--enqueue (car paths) 'force)
              (let ((lines (vulpea-db-sync-test--status-lines
                            #'vulpea-db-sync--process-queue)))
                (should (= 1 (length lines)))
                (should (string-prefix-p "Vulpea: Error updating" (car lines))))
              (should-not warnings)
              (should (hash-table-empty-p vulpea-db-sync--not-indexed)))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-background-summary-counts-failed-files ()
  "Files the worker path could not index are in the background summary.
A deleted file completes as `error' too, but it is not a failure.  The
warning waits for the end of the sync, however many times the worker
catches up with the queue before that."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-failed-bg-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 3))
             (gone (expand-file-name "gone.org" dir)))
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files nil
              (setq vulpea-db-sync--announced t
                    vulpea-db-sync--async-dispatched 3
                    ;; More of the same sync is still queued
                    vulpea-db-sync--queue (list (cons (nth 2 paths) 0)))
              (should (equal (vulpea-db-sync-test--status-lines
                              (lambda ()
                                (vulpea-db-sync--worker-done (nth 0 paths) 'applied 1)
                                (vulpea-db-sync--worker-done gone 'error nil)
                                (vulpea-db-sync--worker-done (nth 1 paths) 'error nil)))
                             '("Vulpea: background sync complete - 2 files (1 updated, 0 unchanged, 1 failed)")))
              (should-not warnings)
              (setq vulpea-db-sync--queue nil
                    vulpea-db-sync--async-dispatched 1)
              (vulpea-db-sync-test--status-lines
               (lambda ()
                 (vulpea-db-sync--worker-done (nth 2 paths) 'error nil)))
              (should (= 1 (length warnings)))
              (should (string-prefix-p "2 files could not be indexed"
                                       (car warnings)))
              (should-not vulpea-db-sync--announced))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-update-directory-counts-failed-files ()
  "The blocking directory scan reports failures the same way."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-failed-dir-" t))
           (vulpea-db-sync-verbose t)
           (vulpea-db-autosync-mode nil)
           (vulpea-db-sync-directories (list dir)))
      (vulpea-db-sync-test--make-org-files dir 3)
      (unwind-protect
          (vulpea-db-sync-test--with-broken-files '("note-001.org")
            (should (equal (car (last (vulpea-db-sync-test--status-lines
                                       (lambda ()
                                         (vulpea-db-sync-update-directory dir 'force)))))
                           "Vulpea: Checked 3 files (2 updated, 0 unchanged, 1 failed)"))
            (should (= 1 (length warnings)))
            (should (string-prefix-p "1 file could not be indexed"
                                     (car warnings))))
        (delete-directory dir t)))))

(ert-deftest vulpea-db-sync-full-scan-warns-once-for-all-directories ()
  "A blocking scan of several directories gives one warning in total."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir-a (make-temp-file "vulpea-failed-a-" t))
             (dir-b (make-temp-file "vulpea-failed-b-" t))
             (vulpea-db-autosync-mode nil)
             (vulpea-db-sync-directories (list dir-a dir-b)))
        (vulpea-db-sync-test--make-org-files dir-a 2)
        (vulpea-db-sync-test--make-org-files dir-b 2)
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files '("note-001.org")
              (vulpea-db-sync-test--status-lines
               (lambda () (vulpea-db-sync-full-scan 'force)))
              (should (= 1 (length warnings)))
              (should (string-prefix-p "2 files could not be indexed"
                                       (car warnings))))
          (delete-directory dir-a t)
          (delete-directory dir-b t))))))

(ert-deftest vulpea-db-sync-full-scan-warns-once-with-dir-locals-change ()
  "A re-index caused by dir-locals shares the warning of its scan.
With autosync off it runs right away, before the scan itself."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-failed-locals-" t))
             (vulpea-db-autosync-mode nil)
             (vulpea-db-sync-directories (list dir))
             (passes 0))
        (vulpea-db-sync-test--make-org-files dir 2)
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files '("note-001.org")
              (cl-letf (((symbol-function 'vulpea-db-sync--check-dir-locals)
                         (lambda (&rest _)
                           (setq passes (1+ passes))
                           (vulpea-db-sync-update-directory dir 'force))))
                (vulpea-db-sync-test--status-lines
                 (lambda () (vulpea-db-sync-full-scan 'force))))
              (should (= 1 passes))
              (should (= 1 (length warnings))))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-aborted-scan-leaves-no-failures-behind ()
  "A scan that is quit does not hand its failed files to a later sync."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (vulpea-db-sync-test--with-broken-files nil
        (condition-case nil
            (vulpea-db-sync--with-one-warning
              (puthash "/tmp/broken.org" t vulpea-db-sync--not-indexed)
              (signal 'quit nil))
          (quit nil))
        (should-not warnings)
        (should (hash-table-empty-p vulpea-db-sync--not-indexed))))))

(ert-deftest vulpea-db-sync-warning-skips-files-deleted-meanwhile ()
  "A file that failed and was deleted before the end is not reported."
  (vulpea-db-sync-test--with-fresh-queue
    (vulpea-db-sync-test--with-broken-files nil
      (puthash "/tmp/vulpea-no-such-file.org" t vulpea-db-sync--not-indexed)
      (vulpea-db-sync--warn-not-indexed)
      (should-not warnings)
      (should (hash-table-empty-p vulpea-db-sync--not-indexed)))))

(ert-deftest vulpea-db-sync-blocking-start-warns-once-with-forced-reindex ()
  "A blocking start that also re-indexes everything gives one warning."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-failed-start-" t))
             (vulpea-db-autosync-mode nil)
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-sync-scan-on-enable 'blocking)
             (vulpea-db-sync-external-method nil)
             (vulpea-db-async-extraction nil)
             (vulpea-db--settings-changed t))
        (vulpea-db-sync-test--make-org-files dir 2)
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files '("note-001.org")
              (vulpea-db-sync-test--status-lines
               (lambda () (vulpea-db-autosync-mode 1)))
              (should-not vulpea-db--settings-changed)
              (should (= 1 (length warnings))))
          (vulpea-db-autosync-mode -1)
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-catch-up-ends-the-sync-it-waited-for ()
  "Catching up warns once and leaves nothing for a later save to report.
The worker finishes while the queue is held, so its last reply cannot
end the sync.  The scan then fails on the same file again, and that is
still one file."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-failed-catch-up-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 2))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-autosync-mode t)
             (busy t))
        (unwind-protect
            (vulpea-db-sync-test--with-broken-files '("note-001.org")
              (setq vulpea-db-sync--announced t
                    vulpea-db-sync--async-dispatched 1)
              (cl-letf (((symbol-function 'vulpea-db-worker-busy-p)
                         (lambda ()
                           (when busy
                             (setq busy nil)
                             (vulpea-db-sync--worker-done
                              (nth 1 paths) 'error nil)
                             t))))
                (vulpea-db-sync-test--status-lines #'vulpea-db-sync-catch-up))
              (should-not vulpea-db-sync--announced)
              (should (hash-table-empty-p vulpea-db-sync--not-indexed))
              (should (= 1 (length warnings)))
              (should (string-prefix-p "1 file could not be indexed"
                                       (car warnings))))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-sync-after-restart-is-announced ()
  "A sync after the mode was turned off mid-sync reports as usual.
Stopping ends the interrupted sync, so the scan that follows when the
mode is turned back on is a new sync with its own start and summary."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-restart-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 3))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction nil)
             (vulpea-db-sync-batch-size 2)
             (vulpea-db-sync--watchers nil)
             (vulpea-db-sync--idle-timer nil)
             (vulpea-db-sync--saved-stamps (make-hash-table :test 'equal))
             (after-save-hook nil))
        (unwind-protect
            (cl-letf (((symbol-function 'vulpea-db-worker-stop) #'ignore)
                      ((symbol-function 'vulpea-db-sync--stop-external-monitoring)
                       #'ignore)
                      ((symbol-function 'vulpea-db-sync--register-org-ids-for)
                       #'ignore))
              (dolist (path paths)
                (vulpea-db-sync--enqueue path))
              (vulpea-db-sync-test--status-lines #'vulpea-db-sync--process-queue)
              (vulpea-db-sync--stop)
              (dolist (path paths)
                (vulpea-db-sync--enqueue path))
              (let ((lines (vulpea-db-sync-test--status-lines
                            (lambda ()
                              (vulpea-db-sync--process-queue)
                              (vulpea-db-sync--process-queue)))))
                (should (equal (car lines) "Vulpea: Syncing 3 files..."))
                (should (string-prefix-p
                         "Vulpea: Sync complete - 3 files (1 updated, 2 unchanged"
                         (cadr lines)))))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-update-file-command-reports-completion ()
  "Re-indexing a file by command reports it; a call from Lisp does not.
With autosync on the command only queues the file, so the summary is
the only answer the command gives."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-update-cmd-" t))
             (path (car (vulpea-db-sync-test--make-org-files dir 1)))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-autosync-mode t)
             (vulpea-db-async-extraction nil))
        (unwind-protect
            (progn
              (vulpea-db-sync-update-file path)
              (should-not (vulpea-db-sync-test--status-lines
                           #'vulpea-db-sync--process-queue))
              (funcall-interactively #'vulpea-db-sync-update-file path)
              (let ((lines (vulpea-db-sync-test--status-lines
                            #'vulpea-db-sync--process-queue)))
                (should (= 1 (length lines)))
                (should (string-prefix-p
                         "Vulpea: Sync complete - 1 file (1 updated, 0 unchanged"
                         (car lines))))
              (should-not vulpea-db-sync--announced))
          (delete-directory dir t))))))

(ert-deftest vulpea-db-sync-dropping-last-queued-files-ends-sync ()
  "A sync whose remaining queued files are removed is over.
It never reaches the end of the queue processing, so dropping the
files ends it: a save afterwards is a single-file sync, and silent."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-db-sync-test--with-fresh-queue
      (let* ((dir (make-temp-file "vulpea-dropped-" t))
             (paths (vulpea-db-sync-test--make-org-files dir 3))
             (vulpea-db-sync-directories (list dir))
             (vulpea-db-async-extraction nil)
             (vulpea-db-sync-batch-size 2)
             (vulpea-db-sync--watchers nil))
        (unwind-protect
            (cl-letf (((symbol-function 'vulpea-db-sync--register-org-ids-for)
                       #'ignore))
              (dolist (path paths)
                (vulpea-db-sync--enqueue path))
              (vulpea-db-sync-test--status-lines #'vulpea-db-sync--process-queue)
              (should vulpea-db-sync--announced)
              (delete-file (nth 2 paths))
              (vulpea-db-sync--handle-removed-file (nth 2 paths))
              (should-not vulpea-db-sync--queue)
              (should-not vulpea-db-sync--announced)
              (should (zerop vulpea-db-sync--processed-total))
              (with-temp-file (nth 0 paths)
                (insert ":PROPERTIES:\n:ID: window-0\n:END:\n#+title: Edited\n"))
              (vulpea-db-sync--enqueue (nth 0 paths))
              (should-not (vulpea-db-sync-test--status-lines
                           #'vulpea-db-sync--process-queue))
              (should (equal "Edited"
                             (vulpea-note-title
                              (vulpea-db-get-by-id "window-0")))))
          (delete-directory dir t))))))

;;; fswatch path normalization (Windows)

(ert-deftest vulpea-db-sync-fswatch-normalize-mingw-backslash ()
  "mingw fswatch reports an upper-case drive and a backslash separator."
  (let ((system-type 'windows-nt))
    (should (equal (vulpea-db-sync--fswatch-normalize-path
                    "C:/Users/foo/notes\\bar.org")
                   "c:/Users/foo/notes/bar.org"))))

(ert-deftest vulpea-db-sync-fswatch-normalize-cygwin-prefix ()
  "Cygwin fswatch reports a /cygdrive/ prefix."
  (let ((system-type 'windows-nt))
    (should (equal (vulpea-db-sync--fswatch-normalize-path
                    "/cygdrive/c/Users/foo/notes/bar.org")
                   "c:/Users/foo/notes/bar.org"))))

(ert-deftest vulpea-db-sync-fswatch-normalize-drive-case ()
  "An upper-case drive letter is lowered to match `expand-file-name'."
  (let ((system-type 'windows-nt))
    (should (equal (vulpea-db-sync--fswatch-normalize-path
                    "C:/Users/foo/notes/bar.org")
                   "c:/Users/foo/notes/bar.org"))))

(ert-deftest vulpea-db-sync-fswatch-normalize-canonical-unchanged ()
  "An already-canonical Windows path is left as-is."
  (let ((system-type 'windows-nt))
    (should (equal (vulpea-db-sync--fswatch-normalize-path
                    "c:/Users/foo/notes/bar.org")
                   "c:/Users/foo/notes/bar.org"))))

(ert-deftest vulpea-db-sync-fswatch-normalize-unix-untouched ()
  "On non-Windows systems paths are returned unchanged.

A backslash is a legal file-name character on Unix and must not be
rewritten."
  (let ((system-type 'gnu/linux))
    (should (equal (vulpea-db-sync--fswatch-normalize-path
                    "/home/user/notes/bar.org")
                   "/home/user/notes/bar.org"))
    (should (equal (vulpea-db-sync--fswatch-normalize-path
                    "/home/user/odd\\name.org")
                   "/home/user/odd\\name.org"))))

(ert-deftest vulpea-db-sync-fswatch-normalize-empty ()
  "nil or empty input yields nil."
  (let ((system-type 'windows-nt))
    (should-not (vulpea-db-sync--fswatch-normalize-path nil))
    (should-not (vulpea-db-sync--fswatch-normalize-path ""))))

(ert-deftest vulpea-db-sync-fswatch-mingw-path-enqueued ()
  "A mingw-style backslash path from fswatch is recognized and enqueued.

Regression test for paths reported by the MSYS2/mingw fswatch build on
Windows, which were silently dropped by the watched-directory check (see
issue #344)."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-fswatch-mingw-" t))
           (file (expand-file-name "note.org" dir))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync-fswatch-path-style 'auto)
           (vulpea-db-sync--fswatch-effective-style nil)
           (vulpea-db-sync--fswatch-seen-valid-event nil))
      (unwind-protect
          (progn
            (with-temp-file file
              (insert ":PROPERTIES:\n:ID: mingw-note\n:END:\n#+TITLE: Mingw\n"))
            ;; Simulate mingw fswatch: backslash before the file name.
            ;; Pretend we are on Windows so backslash separators are
            ;; normalized; the temp paths themselves stay POSIX, and file
            ;; I/O above runs under the real `system-type'.  The
            ;; watched-directory check resolves paths with `file-truename',
            ;; which under a faked `windows-nt' calls `w32-long-file-name'
            ;; (void off Windows); stub it to identity, standing in for the
            ;; real function that exists on Windows.
            (cl-letf (((symbol-function 'w32-long-file-name) #'identity))
              (let ((system-type 'windows-nt))
                (vulpea-db-sync--fswatch-filter
                 nil (format "%s\\note.org|||Updated\n" dir))))
            (should (= (length vulpea-db-sync--queue) 1))
            ;; The enqueued path must be the canonical forward-slash form
            ;; so downstream DB lookups match.
            (should (equal (caar vulpea-db-sync--queue) file)))
        (when (file-directory-p dir)
          (delete-directory dir t))))))

;;; fswatch Cygwin support (Windows)

(ert-deftest vulpea-db-sync-fswatch-to-cygwin-path ()
  "A native Windows path is converted to the /cygdrive/ form."
  (should (equal (vulpea-db-sync--fswatch-to-cygwin-path "c:/Users/foo/notes")
                 "/cygdrive/c/Users/foo/notes"))
  ;; Upper-case drive is lowered.
  (should (equal (vulpea-db-sync--fswatch-to-cygwin-path "C:/X/y")
                 "/cygdrive/c/X/y"))
  ;; Backslashes are converted too.
  (should (equal (vulpea-db-sync--fswatch-to-cygwin-path "c:\\X\\y")
                 "/cygdrive/c/X/y"))
  ;; A path with no drive letter is returned unchanged.
  (should (equal (vulpea-db-sync--fswatch-to-cygwin-path "/home/foo/notes")
                 "/home/foo/notes")))

(ert-deftest vulpea-db-sync-fswatch-resolve-style ()
  "Path style honors the option, falling back to detection in auto mode."
  (let ((vulpea-db-sync--fswatch-effective-style nil))
    (let ((vulpea-db-sync-fswatch-path-style 'native))
      (should (eq (vulpea-db-sync--fswatch-resolve-style) 'native)))
    (let ((vulpea-db-sync-fswatch-path-style 'cygwin))
      (should (eq (vulpea-db-sync--fswatch-resolve-style) 'cygwin)))
    ;; auto with nothing detected yet defaults to native
    (let ((vulpea-db-sync-fswatch-path-style 'auto))
      (should (eq (vulpea-db-sync--fswatch-resolve-style) 'native)))
    ;; auto honors a previously detected style
    (let ((vulpea-db-sync-fswatch-path-style 'auto)
          (vulpea-db-sync--fswatch-effective-style 'cygwin))
      (should (eq (vulpea-db-sync--fswatch-resolve-style) 'cygwin)))))

(ert-deftest vulpea-db-sync-fswatch-cygwin-error-p ()
  "The Cygwin path-handling error is recognized; valid output is not."
  (should (vulpea-db-sync--fswatch-cygwin-error-p
           "Invalid handle when opening C:\\Users\\me\\notes."))
  (should-not (vulpea-db-sync--fswatch-cygwin-error-p
               "c:/Users/me/notes/file.org|||Updated"))
  (should-not (vulpea-db-sync--fswatch-cygwin-error-p nil)))

(ert-deftest vulpea-db-sync-fswatch-auto-switches-to-cygwin ()
  "Auto mode flips to the Cygwin style when native paths error out."
  (let ((vulpea-db-sync-fswatch-path-style 'auto)
        (vulpea-db-sync--fswatch-effective-style nil)
        (vulpea-db-sync--fswatch-seen-valid-event nil)
        (vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync--fswatch-buffer "")
        (system-type 'windows-nt)
        (setup-called 0))
    (cl-letf (((symbol-function 'vulpea-db-sync--setup-fswatch)
               (lambda () (setq setup-called (1+ setup-called)))))
      (vulpea-db-sync--fswatch-filter
       nil "Invalid handle when opening C:\\Users\\me\\notes.\n")
      (should (eq vulpea-db-sync--fswatch-effective-style 'cygwin))
      (should (= setup-called 1)))))

(ert-deftest vulpea-db-sync-fswatch-auto-no-switch-after-valid ()
  "A watcher that already produced events is not switched by a stray error."
  (let ((vulpea-db-sync-fswatch-path-style 'auto)
        (vulpea-db-sync--fswatch-effective-style nil)
        ;; Pretend a valid event was already seen.
        (vulpea-db-sync--fswatch-seen-valid-event t)
        (vulpea-db-sync--fswatch-process nil)
        (vulpea-db-sync--fswatch-buffer "")
        (system-type 'windows-nt)
        (setup-called 0))
    (cl-letf (((symbol-function 'vulpea-db-sync--setup-fswatch)
               (lambda () (setq setup-called (1+ setup-called)))))
      (vulpea-db-sync--fswatch-filter
       nil "Invalid handle when opening C:\\Users\\me\\notes.\n")
      (should (null vulpea-db-sync--fswatch-effective-style))
      (should (= setup-called 0)))))

;;; Dir-Locals Tracking Tests

(defun vulpea-db-sync-test--write-note (path id title)
  "Write an org note with ID and TITLE to PATH."
  (with-temp-file path
    (insert (format ":PROPERTIES:\n:ID: %s\n:END:\n#+TITLE: %s\n"
                    id title))))

(defmacro vulpea-db-sync-test--with-reaction-spy (reactions &rest body)
  "Execute BODY with `vulpea-db-sync-update-directory' stubbed.
Calls are recorded in REACTIONS (a list variable bound by the
caller) as (DIR . FORCE) conses, newest first."
  (declare (indent 1))
  `(cl-letf (((symbol-function 'vulpea-db-sync-update-directory)
              (lambda (dir &optional force)
                (push (cons dir force) ,reactions))))
     ,@body))

(ert-deftest vulpea-db-sync-dir-locals-file-p ()
  "Only dir-locals files outside hidden directories qualify."
  (should (vulpea-db-sync--dir-locals-file-p "/notes/.dir-locals.el"))
  (should (vulpea-db-sync--dir-locals-file-p "/notes/sub/.dir-locals-2.el"))
  (should-not (vulpea-db-sync--dir-locals-file-p nil))
  (should-not (vulpea-db-sync--dir-locals-file-p "/notes/note.org"))
  (should-not (vulpea-db-sync--dir-locals-file-p "/notes/dir-locals.el"))
  (should-not (vulpea-db-sync--dir-locals-file-p "/notes/.dir-locals.el~"))
  ;; Files under hidden directories are invisible to vulpea, their
  ;; dir-locals govern nothing that is indexed
  (should-not (vulpea-db-sync--dir-locals-file-p "/notes/.git/.dir-locals.el")))

(ert-deftest vulpea-db-sync-dir-locals-reaction-auto ()
  "In auto mode the gate follows parse method and extractor declarations.
Both `find-file' and `temp-buffer' apply dir-locals while parsing
\(the per-file `org-mode' rerun hacks local variables since Emacs
26); only `single-temp-buffer' never does."
  (let ((vulpea-db-sync-reindex-on-dir-locals-change 'auto)
        (vulpea-db--extractors nil))
    (let ((vulpea-db-parse-method 'single-temp-buffer))
      (should-not (vulpea-db-sync--dir-locals-reaction-p)))
    (let ((vulpea-db-parse-method 'temp-buffer))
      (should (vulpea-db-sync--dir-locals-reaction-p)))
    (let ((vulpea-db-parse-method 'find-file))
      (should (vulpea-db-sync--dir-locals-reaction-p)))
    ;; A registered extractor declaring :reads-dir-locals t enables the
    ;; reaction regardless of parse method
    (let ((vulpea-db-parse-method 'single-temp-buffer)
          (vulpea-db--extractors
           (list (make-vulpea-extractor :name 'x :extract-fn #'ignore
                                        :reads-dir-locals t))))
      (should (vulpea-db-sync--dir-locals-reaction-p)))
    ;; An extractor without the declaration does not
    (let ((vulpea-db-parse-method 'single-temp-buffer)
          (vulpea-db--extractors
           (list (make-vulpea-extractor :name 'x :extract-fn #'ignore))))
      (should-not (vulpea-db-sync--dir-locals-reaction-p)))))

(ert-deftest vulpea-db-sync-dir-locals-reaction-forced ()
  "Explicit t / nil override the auto detection in both directions."
  (let ((vulpea-db--extractors nil))
    (let ((vulpea-db-sync-reindex-on-dir-locals-change t)
          (vulpea-db-parse-method 'temp-buffer))
      (should (vulpea-db-sync--dir-locals-reaction-p)))
    (let ((vulpea-db-sync-reindex-on-dir-locals-change nil)
          (vulpea-db-parse-method 'find-file))
      (should-not (vulpea-db-sync--dir-locals-reaction-p)))))

(ert-deftest vulpea-db-sync-dir-locals-event-reacts-on-real-change ()
  "Create, edit and delete of a dir-locals file re-index the subtree.
A touch that leaves content unchanged does not."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-1" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        ;; Creation
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should (= (length reactions) 1))
        (should (equal (caar reactions) root))
        (should (eq (cdar reactions) 'force))
        (should (vulpea-db--get-dir-locals-hash dl))
        ;; Touch without content change: tracked, but no reaction
        (set-file-times dl (time-add (current-time) 5))
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should (= (length reactions) 1))
        ;; Content change
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 100))))"))
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should (= (length reactions) 2))
        ;; Deletion
        (delete-file dl)
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should (= (length reactions) 3))
        (should-not (vulpea-db--get-dir-locals-hash dl))
        ;; Deletion of an untracked file: nothing to react to
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should (= (length reactions) 3))))))

(ert-deftest vulpea-db-sync-dir-locals-event-tracks-without-reaction-when-off ()
  "With the gate off, hashes are still tracked but nothing is re-indexed."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change nil)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-2" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should-not reactions)
        (should (vulpea-db--get-dir-locals-hash dl))))))

(ert-deftest vulpea-db-sync-dir-locals-no-reaction-without-org-files ()
  "A dir-locals change in a subtree without org files re-indexes nothing."
  (vulpea-test--with-temp-notes-dir
    (let ((dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--with-reaction-spy reactions
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should-not reactions)
        ;; Still tracked, so a later change is diffed correctly
        (should (vulpea-db--get-dir-locals-hash dl))))))

(ert-deftest vulpea-db-sync-dir-locals-react-message ()
  "The reaction announces the affected directory and file count."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil)
          (messages nil))
      (vulpea-db-sync-test--write-note note "dl-note-3" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        (cl-letf (((symbol-function 'message)
                   (lambda (fmt &rest args)
                     (push (apply #'format fmt args) messages))))
          (with-temp-file dl
            (insert "((org-mode . ((fill-column . 80))))"))
          (vulpea-db-sync--handle-dir-locals-event dl)))
      (should (seq-some
               (lambda (m)
                 (string-match-p "dir-locals .* under .*, re-indexing 1 file"
                                 m))
               messages)))))

(ert-deftest vulpea-db-sync-dir-locals-check-baseline-is-quiet ()
  "The first scan only records hashes; it never re-indexes.
There is no way to distinguish \"existed all along\" from \"created
while the feature was not yet tracking\", and reacting would force a
redundant full pass on every fresh database."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-4" "Note")
      (vulpea-db-update-file note)
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (vulpea-db-sync-test--with-reaction-spy reactions
        (vulpea-db-sync--check-dir-locals (list note))
        (should-not reactions)
        (should (vulpea-db--get-dir-locals-hash dl))))))

(ert-deftest vulpea-db-sync-dir-locals-check-detects-offline-edit ()
  "An edit made while Emacs was closed is caught by the startup scan."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-5" "Note")
      (vulpea-db-update-file note)
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (vulpea-db-sync-test--with-reaction-spy reactions
        ;; Baseline
        (vulpea-db-sync--check-dir-locals (list note))
        (should-not reactions)
        ;; "Offline" edit (different size, so mtime resolution is moot)
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 100) (my-var . t))))"))
        (vulpea-db-sync--check-dir-locals (list note))
        (should (= (length reactions) 1))
        (should (equal (caar reactions) root))
        (should (eq (cdar reactions) 'force))
        ;; Unchanged on the next scan: quiet
        (vulpea-db-sync--check-dir-locals (list note))
        (should (= (length reactions) 1))))))

(ert-deftest vulpea-db-sync-dir-locals-check-detects-offline-create ()
  "A dir-locals file created while Emacs was closed is caught."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-6" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        ;; Baseline without any dir-locals file
        (vulpea-db-sync--check-dir-locals (list note))
        (should-not reactions)
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        (vulpea-db-sync--check-dir-locals (list note))
        (should (= (length reactions) 1))))))

(ert-deftest vulpea-db-sync-dir-locals-check-detects-offline-delete ()
  "A dir-locals file deleted while Emacs was closed is caught."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-7" "Note")
      (vulpea-db-update-file note)
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (vulpea-db-sync-test--with-reaction-spy reactions
        (vulpea-db-sync--check-dir-locals (list note))
        (should-not reactions)
        (delete-file dl)
        (vulpea-db-sync--check-dir-locals (list note))
        (should (= (length reactions) 1))
        (should-not (vulpea-db--get-dir-locals-hash dl))))))

(ert-deftest vulpea-db-sync-dir-locals-check-finds-parent-dir-locals ()
  "A dir-locals file above the note's own directory is tracked too."
  (vulpea-test--with-temp-notes-dir
    (let* ((subdir (file-name-as-directory (expand-file-name "sub" root)))
           (note (expand-file-name "note.org" subdir))
           (dl (expand-file-name ".dir-locals.el" root))
           (vulpea-db-sync-reindex-on-dir-locals-change t)
           (reactions nil))
      (make-directory subdir)
      (vulpea-db-sync-test--write-note note "dl-note-8" "Note")
      (vulpea-db-update-file note)
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (vulpea-db-sync-test--with-reaction-spy reactions
        (vulpea-db-sync--check-dir-locals (list note))
        (should (vulpea-db--get-dir-locals-hash dl))
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 100) (my-var . t))))"))
        (vulpea-db-sync--check-dir-locals (list note))
        (should (= (length reactions) 1))
        (should (equal (caar reactions) root))))))

(ert-deftest vulpea-db-sync-dir-locals-candidate-dirs-per-directory ()
  "Candidate directories are worked out once per directory, not per file.
The startup scan hands over every file it found, and expanding each
of them again took over half a second at 100k files in a thousand
directories."
  (let* ((root (file-name-as-directory
                (file-truename (make-temp-file "vulpea-test-" t))))
         (vulpea-db-sync-directories (list root))
         (files (cl-loop for dir in '("a/" "a/b/" "c/")
                         append (cl-loop for i below 20
                                         collect (format "%s%snote-%d.org"
                                                         root dir i))))
         (expansions 0))
    (unwind-protect
        (let ((dirs (cl-letf* ((orig (symbol-function 'expand-file-name))
                               ((symbol-function 'expand-file-name)
                                (lambda (&rest args)
                                  (setq expansions (1+ expansions))
                                  (apply orig args))))
                      (vulpea-db-sync--dir-locals-candidate-dirs files))))
          (should (equal (sort dirs #'string<)
                         (mapcar (lambda (dir) (concat root dir))
                                 '("" "a/" "a/b/" "c/"))))
          ;; The root, then one per directory holding files
          (should (<= expansions 4)))
      (delete-directory root t))))

(ert-deftest vulpea-db-sync-dir-locals-check-drops-untracked-rows ()
  "Rows outside `vulpea-db-sync-directories' are dropped silently."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-9" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        (vulpea-db-sync--check-dir-locals (list note))
        (vulpea-db--update-dir-locals-hash
         "/nonexistent-elsewhere/.dir-locals.el" "stale" 1.0 10)
        (vulpea-db-sync--check-dir-locals (list note))
        (should-not reactions)
        (should-not (vulpea-db--get-dir-locals-hash
                     "/nonexistent-elsewhere/.dir-locals.el"))))))

(ert-deftest vulpea-db-sync-file-notify-routes-dir-locals ()
  "File-notify events for dir-locals files reach the handler."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-10" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        (vulpea-db-sync--file-notify-callback (list 'dummy 'changed dl))
        (should (= (length reactions) 1))
        (should (vulpea-db--get-dir-locals-hash dl))
        ;; Deletion event
        (delete-file dl)
        (vulpea-db-sync--file-notify-callback (list 'dummy 'deleted dl))
        (should (= (length reactions) 2))
        (should-not (vulpea-db--get-dir-locals-hash dl))))))

(ert-deftest vulpea-db-sync-file-notify-renamed-dir-locals ()
  "Renames to and from the dir-locals name are handled on both sides."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (other (expand-file-name "dir-locals.bak" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-11" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        (vulpea-db-sync--handle-dir-locals-event dl)
        (should (= (length reactions) 1))
        ;; Renamed away: dir-locals no longer applies
        (rename-file dl other)
        (vulpea-db-sync--file-notify-callback
         (list 'dummy 'renamed dl other))
        (should (= (length reactions) 2))
        (should-not (vulpea-db--get-dir-locals-hash dl))
        ;; Renamed back into place
        (rename-file other dl)
        (vulpea-db-sync--file-notify-callback
         (list 'dummy 'renamed other dl))
        (should (= (length reactions) 3))
        (should (vulpea-db--get-dir-locals-hash dl))))))

(ert-deftest vulpea-db-sync-fswatch-routes-dir-locals ()
  "fswatch events for dir-locals files reach the handler."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (vulpea-db-sync--fswatch-buffer "")
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-12" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync-test--with-reaction-spy reactions
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 80))))"))
        (vulpea-db-sync--fswatch-filter nil (format "%s|||Updated\n" dl))
        (should (= (length reactions) 1))
        (should (vulpea-db--get-dir-locals-hash dl))
        ;; Removal
        (delete-file dl)
        (vulpea-db-sync--fswatch-filter nil (format "%s|||Removed\n" dl))
        (should (= (length reactions) 2))
        (should-not (vulpea-db--get-dir-locals-hash dl))))))

(ert-deftest vulpea-db-sync-fswatch-directory-created-checks-dir-locals ()
  "A directory appearing via fswatch is scanned for dir-locals files too."
  (vulpea-test--with-temp-notes-dir
    (let* ((subdir (file-name-as-directory (expand-file-name "moved-in" root)))
           (note (expand-file-name "note.org" subdir))
           (dl (expand-file-name ".dir-locals.el" subdir))
           (vulpea-db-sync-reindex-on-dir-locals-change nil)
           (vulpea-db-sync--fswatch-buffer "")
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil))
      (clrhash vulpea-db-sync--queue-set)
      (make-directory subdir)
      (vulpea-db-sync-test--write-note note "dl-note-13" "Note")
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (vulpea-db-sync--fswatch-filter
       nil (format "%s|||Created\n" (directory-file-name subdir)))
      ;; Org file inside is queued (existing behavior) and the
      ;; dir-locals file is now tracked
      (should (assoc note vulpea-db-sync--queue))
      (should (vulpea-db--get-dir-locals-hash dl)))))

(ert-deftest vulpea-db-sync-polling-detects-dir-locals-changes ()
  "The polling backend picks up dir-locals edits between ticks."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-14" "Note")
      (vulpea-db-update-file note)
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (vulpea-db-sync-test--with-reaction-spy reactions
        ;; Baseline
        (vulpea-db-sync--check-dir-locals (list note))
        (with-temp-file dl
          (insert "((org-mode . ((fill-column . 100) (my-var . t))))"))
        ;; A poll tick diffs dir-locals along with the org files
        (let ((vulpea-db-sync--queue nil)
              (vulpea-db-sync--queue-tail nil))
          (vulpea-db-sync--check-external-changes-with-files (list note)))
        (should (= (length reactions) 1))))))

(ert-deftest vulpea-db-sync-dir-locals-react-queues-under-autosync ()
  "With autosync on, the reaction enqueues force marks, never blocks.
Reactions fire from process filters, sentinels and timers;
synchronous extraction there would freeze Emacs with quits
inhibited, so the subtree must flow through the regular queue."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (vulpea-db-autosync-mode t)
          (vulpea-db-sync--queue nil)
          (vulpea-db-sync--queue-tail nil)
          (vulpea-db-sync--timer nil)
          (update-directory-called nil))
      (clrhash vulpea-db-sync--queue-set)
      (clrhash vulpea-db-sync--force-set)
      (vulpea-db-sync-test--write-note note "dl-note-15" "Note")
      (vulpea-db-update-file note)
      (unwind-protect
          (progn
            (cl-letf (((symbol-function 'vulpea-db-sync-update-directory)
                       (lambda (&rest _) (setq update-directory-called t))))
              (with-temp-file dl
                (insert "((org-mode . ((fill-column . 80))))"))
              (vulpea-db-sync--handle-dir-locals-event dl))
            (should-not update-directory-called)
            (should (assoc note vulpea-db-sync--queue))
            (should (gethash note vulpea-db-sync--force-set)))
        (when vulpea-db-sync--timer
          (cancel-timer vulpea-db-sync--timer))
        (clrhash vulpea-db-sync--queue-set)
        (clrhash vulpea-db-sync--force-set)))))

(ert-deftest vulpea-db-sync-dir-locals-react-survives-deleted-directory ()
  "An event for a dir-locals file in a removed subtree must not signal.
Deleting a whole subtree delivers the dir-locals event after the
directory is gone; a signal here would abort the surrounding fswatch
batch or the startup scan callback."
  (vulpea-test--with-temp-notes-dir
    (let* ((subdir (file-name-as-directory (expand-file-name "proj" root)))
           (note (expand-file-name "note.org" subdir))
           (dl (expand-file-name ".dir-locals.el" subdir))
           (vulpea-db-sync-reindex-on-dir-locals-change t)
           (reactions nil))
      (make-directory subdir)
      (vulpea-db-sync-test--write-note note "dl-note-16" "Note")
      (vulpea-db-update-file note)
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (let ((vulpea-db-sync-reindex-on-dir-locals-change nil))
        (vulpea-db-sync--handle-dir-locals-event dl))
      (should (vulpea-db--get-dir-locals-hash dl))
      (delete-directory subdir t)
      (vulpea-db-sync-test--with-reaction-spy reactions
        (vulpea-db-sync--handle-dir-locals-event dl))
      (should-not (vulpea-db--get-dir-locals-hash dl))
      ;; Nothing left under the directory, so nothing to re-index
      (should-not reactions))))

(ert-deftest vulpea-db-sync-dir-locals-event-establishes-baseline ()
  "Rows written by live events count as an established baseline.
Otherwise this sequence silently swallows an offline edit: events
track the file in session 1 (no scan ever runs, e.g.
`vulpea-db-sync-scan-on-enable' nil), the file is edited while Emacs
is closed, and the first-ever scan in session 2 treats its diff as
baseline noise."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root))
          (dl (expand-file-name ".dir-locals.el" root))
          (vulpea-db-sync-reindex-on-dir-locals-change t)
          (reactions nil))
      (vulpea-db-sync-test--write-note note "dl-note-17" "Note")
      (vulpea-db-update-file note)
      ;; Live event tracks the file; no scan has ever run
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (let ((vulpea-db-sync-reindex-on-dir-locals-change nil))
        (vulpea-db-sync--handle-dir-locals-event dl))
      ;; "Offline" edit, then the first scan: must diff, not baseline
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 100) (my-var . t))))"))
      (vulpea-db-sync-test--with-reaction-spy reactions
        (vulpea-db-sync--check-dir-locals (list note)))
      (should (= (length reactions) 1)))))

(ert-deftest vulpea-db-sync-dir-locals-clear-resets-baseline ()
  "`vulpea-db-clear' drops the baseline marker along with the rows.
A kept marker would make the post-clear rescan treat every
dir-locals file as newly created and fire spurious reactions."
  (vulpea-test--with-temp-notes-dir
    (let ((note (expand-file-name "note.org" root)))
      (vulpea-db-sync-test--write-note note "dl-note-18" "Note")
      (vulpea-db-update-file note)
      (vulpea-db-sync--check-dir-locals (list note))
      (should (vulpea-db-sync--dir-locals-baseline-p))
      (vulpea-db-clear)
      (should-not (vulpea-db-sync--dir-locals-baseline-p)))))

(ert-deftest vulpea-db-sync-handle-removed-directory-drops-dir-locals-rows ()
  "Removing a directory drops dir-locals rows under it."
  (vulpea-test--with-temp-notes-dir
    (let* ((subdir (file-name-as-directory (expand-file-name "sub" root)))
           (dl (expand-file-name ".dir-locals.el" subdir)))
      (make-directory subdir)
      (with-temp-file dl
        (insert "((org-mode . ((fill-column . 80))))"))
      (let ((vulpea-db-sync-reindex-on-dir-locals-change nil))
        (vulpea-db-sync--handle-dir-locals-event dl))
      (should (vulpea-db--get-dir-locals-hash dl))
      (delete-directory subdir t)
      (vulpea-db-sync--handle-removed-file (directory-file-name subdir))
      (should-not (vulpea-db--get-dir-locals-hash dl)))))

;;; Directory Helpers (runtime add/remove)

(ert-deftest vulpea-db-sync-add-directory-appends-normalized ()
  "Adding appends the normalized directory to the end of the list.

The head of `vulpea-db-sync-directories' is the default creation
target for new notes (`vulpea--default-directory'), so adding a sync
directory must never displace it."
  (let* ((dir1 (make-temp-file "vulpea-add-first-" t))
         (dir2 (make-temp-file "vulpea-add-second-" t))
         (vulpea-db-autosync-mode nil)
         (vulpea-db-sync-directories (list dir1)))
    (unwind-protect
        (progn
          (should (commandp #'vulpea-db-sync-add-directory))
          ;; Passed without a trailing slash, stored with one
          (should (equal (file-name-as-directory dir2)
                         (vulpea-db-sync-add-directory dir2)))
          ;; Appended after the existing entry, which is left as typed
          (should (equal (list dir1 (file-name-as-directory dir2))
                         vulpea-db-sync-directories)))
      (delete-directory dir1 t)
      (delete-directory dir2 t))))

(ert-deftest vulpea-db-sync-add-directory-dedupes-spellings ()
  "Adding an already-present directory is a no-op, whatever the spelling."
  (let* ((dir (make-temp-file "vulpea-add-dup-" t))
         (vulpea-db-autosync-mode nil)
         ;; Stored without a trailing slash
         (vulpea-db-sync-directories (list dir)))
    (unwind-protect
        (progn
          ;; Same directory spelled with a trailing slash
          (should-not (vulpea-db-sync-add-directory
                       (file-name-as-directory dir)))
          (should (equal (list dir) vulpea-db-sync-directories)))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-add-directory-without-autosync-edits-variable-only ()
  "Without autosync, adding only edits the variable: no watch, no indexing."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-add-offline-" t))
           (vulpea-db-autosync-mode nil)
           (vulpea-db-sync-directories nil)
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--poll-timer nil))
      (unwind-protect
          (progn
            (with-temp-file (expand-file-name "note.org" dir)
              (insert ":PROPERTIES:\n:ID: offline-add\n:END:\n#+TITLE: Offline\n"))
            (vulpea-db-sync-add-directory dir)
            (should (equal (list (file-name-as-directory dir))
                           vulpea-db-sync-directories))
            (should-not vulpea-db-sync--watchers)
            (should-not vulpea-db-sync--queue)
            (should-not vulpea-db-sync--fswatch-process)
            (should-not vulpea-db-sync--poll-timer)
            (should-not (vulpea-db-get-by-id "offline-add")))
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir t)))))

(ert-deftest vulpea-db-sync-add-directory-watches-and-indexes ()
  "With autosync active, adding watches and indexes just that directory."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir1 (make-temp-file "vulpea-add-live1-" t))
           (dir2 (make-temp-file "vulpea-add-live2-" t))
           (file1 (expand-file-name "one.org" dir1))
           (file2 (expand-file-name "two.org" dir2))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir1))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--poll-timer nil)
           (vulpea-db-sync--processing nil)
           (vulpea-db-sync--queue-total 0)
           (vulpea-db-sync--processed-total 0)
           (vulpea-db-sync--updated-total 0))
      (unwind-protect
          (progn
            (with-temp-file file1
              (insert ":PROPERTIES:\n:ID: live-one\n:END:\n#+TITLE: One\n"))
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: live-two\n:END:\n#+TITLE: Two\n"))
            ;; Simulate the running filenotify backend covering dir1
            (vulpea-db-sync--watch-directory dir1)
            (vulpea-db-sync-add-directory dir2)
            ;; The new directory is watched...
            (should (assoc (file-name-as-directory dir2)
                           vulpea-db-sync--watchers))
            ;; ...and only its files were enqueued
            (should (equal (list file2)
                           (mapcar #'car vulpea-db-sync--queue)))
            (vulpea-db-sync--process-queue)
            (should (vulpea-db-get-by-id "live-two"))
            ;; dir1 was not rescanned
            (should-not (vulpea-db-get-by-id "live-one")))
        (dolist (entry vulpea-db-sync--watchers)
          (ignore-errors (file-notify-rm-watch (cdr entry))))
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir1 t)
        (delete-directory dir2 t)))))

(ert-deftest vulpea-db-sync-add-directory-relaunches-fswatch ()
  "With fswatch running, adding relaunches it with the extended argv."
  (skip-unless (executable-find "fswatch"))
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir1 (make-temp-file "vulpea-add-fsw1-" t))
           (dir2 (make-temp-file "vulpea-add-fsw2-" t))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method 'fswatch)
           (vulpea-db-sync-directories (list dir1))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--fswatch-buffer "")
           (vulpea-db-sync--poll-timer nil)
           (vulpea-db-sync--queue-total 0)
           (vulpea-db-sync--processed-total 0)
           (vulpea-db-sync--updated-total 0))
      (unwind-protect
          (progn
            (vulpea-db-sync--setup-fswatch)
            (let ((old vulpea-db-sync--fswatch-process))
              (should (process-live-p old))
              (vulpea-db-sync-add-directory dir2)
              ;; A fresh process with both roots in its argv
              (should (process-live-p vulpea-db-sync--fswatch-process))
              (should-not (eq old vulpea-db-sync--fswatch-process))
              (let ((cmd (process-command vulpea-db-sync--fswatch-process)))
                (should (member dir1 cmd))
                (should (member (file-name-as-directory dir2) cmd)))
              ;; The old process was detached, not left to respawn
              (should (eq (process-sentinel old) #'ignore))
              (should-not vulpea-db-sync--fswatch-restart-timer)
              ;; fswatch stays the only backend
              (should-not vulpea-db-sync--watchers)))
        (vulpea-db-sync--stop-external-monitoring)
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir1 t)
        (delete-directory dir2 t)))))

(ert-deftest vulpea-db-sync-add-directory-extends-poll-cache ()
  "With polling active, adding covers the new directory's files."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir1 (make-temp-file "vulpea-add-poll1-" t))
           (dir2 (make-temp-file "vulpea-add-poll2-" t))
           (file2 (expand-file-name "polled.org" dir2))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method 'poll)
           (vulpea-db-sync-directories (list dir1))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--poll-timer nil)
           (vulpea-db-sync--file-attributes (make-hash-table :test 'equal))
           (vulpea-db-sync--queue-total 0)
           (vulpea-db-sync--processed-total 0)
           (vulpea-db-sync--updated-total 0))
      (unwind-protect
          (progn
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: polled\n:END:\n#+TITLE: Polled\n"))
            (vulpea-db-sync--setup-polling)
            (should vulpea-db-sync--poll-timer)
            (vulpea-db-sync-add-directory dir2)
            ;; Attributes cached, so the next tick has a baseline for DIR2
            (should (gethash file2 vulpea-db-sync--file-attributes))
            ;; The polling backend runs alongside filenotify; the new
            ;; directory gets a watcher like the others did at start
            (should (assoc (file-name-as-directory dir2)
                           vulpea-db-sync--watchers)))
        (vulpea-db-sync--stop-external-monitoring)
        (dolist (entry vulpea-db-sync--watchers)
          (ignore-errors (file-notify-rm-watch (cdr entry))))
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir1 t)
        (delete-directory dir2 t)))))

(ert-deftest vulpea-db-sync-add-remove-directory-symlinked-root ()
  "Adding and removing a symlinked root manages truename-keyed watchers.

Watches on a symlinked configured root land on its truename (see
`vulpea-db-sync--watch-directory'), so adding must resolve the link
and removing must dismantle the truename-keyed entries."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((base (make-temp-file "vulpea-dir-symroot-" t))
           (real (expand-file-name "real" base))
           (link (expand-file-name "link" base))
           (dir1 (make-temp-file "vulpea-dir-plain-" t))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir1))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--poll-timer nil)
           (vulpea-db-sync--queue-total 0)
           (vulpea-db-sync--processed-total 0)
           (vulpea-db-sync--updated-total 0))
      (unwind-protect
          (progn
            (make-directory real)
            (make-symbolic-link real link)
            (vulpea-db-sync--watch-directory dir1 'root)
            (vulpea-db-sync-add-directory link)
            ;; The watch landed on the resolved tree, even though the
            ;; stored entry carries a trailing slash (which hides the
            ;; link from `file-symlink-p')
            (should (assoc (file-truename link) vulpea-db-sync--watchers))
            (vulpea-db-sync-remove-directory link)
            ;; ...and is dismantled again, leaving the other root alone
            (should-not (assoc (file-truename link)
                               vulpea-db-sync--watchers))
            (should (assoc dir1 vulpea-db-sync--watchers)))
        (dolist (entry vulpea-db-sync--watchers)
          (ignore-errors (file-notify-rm-watch (cdr entry))))
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory base t)
        (delete-directory dir1 t)))))

(ert-deftest vulpea-db-sync-remove-directory-updates-variable ()
  "Removing matches any spelling and is a clean no-op when absent."
  (let* ((dir1 (make-temp-file "vulpea-rm-var1-" t))
         (dir2 (make-temp-file "vulpea-rm-var2-" t))
         (vulpea-db-autosync-mode nil)
         ;; Stored without trailing slashes
         (vulpea-db-sync-directories (list dir1 dir2)))
    (unwind-protect
        (progn
          (should (commandp #'vulpea-db-sync-remove-directory))
          ;; Other spelling of dir2: trailing slash
          (should (equal (file-name-as-directory dir2)
                         (vulpea-db-sync-remove-directory
                          (file-name-as-directory dir2))))
          (should (equal (list dir1) vulpea-db-sync-directories))
          ;; Absent now: no-op
          (should-not (vulpea-db-sync-remove-directory dir2))
          (should (equal (list dir1) vulpea-db-sync-directories)))
      (delete-directory dir1 t)
      (delete-directory dir2 t))))

(ert-deftest vulpea-db-sync-remove-directory-unwatches-and-cleans-db ()
  "With autosync active, removing unwatches the directory and drops its rows."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir1 (make-temp-file "vulpea-rm-live1-" t))
           (dir2 (make-temp-file "vulpea-rm-live2-" t))
           (file1 (expand-file-name "keep.org" dir1))
           (file2 (expand-file-name "drop.org" dir2))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir1 dir2))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--poll-timer nil))
      (unwind-protect
          (progn
            (with-temp-file file1
              (insert ":PROPERTIES:\n:ID: keep\n:END:\n#+TITLE: Keep\n"))
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: drop\n:END:\n#+TITLE: Drop\n"))
            (vulpea-db-update-file file1)
            (vulpea-db-update-file file2)
            (vulpea-db-sync--watch-directory dir1)
            (vulpea-db-sync--watch-directory dir2)
            (should (assoc dir2 vulpea-db-sync--watchers))
            (should (equal (file-name-as-directory dir2)
                           (vulpea-db-sync-remove-directory dir2)))
            (should (equal (list dir1) vulpea-db-sync-directories))
            ;; Watchers of the removed directory are gone, others stay
            (should-not (assoc dir2 vulpea-db-sync--watchers))
            (should (assoc dir1 vulpea-db-sync--watchers))
            ;; Rows under the removed directory are gone, others stay
            (should-not (vulpea-db-get-by-id "drop"))
            (should-not (vulpea-db--get-file-hash file2))
            (should (vulpea-db-get-by-id "keep"))
            (should (vulpea-db--get-file-hash file1)))
        (dolist (entry vulpea-db-sync--watchers)
          (ignore-errors (file-notify-rm-watch (cdr entry))))
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir1 t)
        (delete-directory dir2 t)))))

(ert-deftest vulpea-db-sync-remove-directory-purges-pending-queue ()
  "Removing drops queued entries under the directory, keeping the rest."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir1 (make-temp-file "vulpea-rm-queue1-" t))
           (dir2 (make-temp-file "vulpea-rm-queue2-" t))
           (file1 (expand-file-name "keep.org" dir1))
           (file2 (expand-file-name "drop.org" dir2))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir1 dir2))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--poll-timer nil))
      (unwind-protect
          (progn
            (with-temp-file file1 (insert "stub"))
            (with-temp-file file2 (insert "stub"))
            (vulpea-db-sync--enqueue file1)
            (vulpea-db-sync--enqueue file2 'force)
            (vulpea-db-sync-remove-directory dir2)
            (should (equal (list file1)
                           (mapcar #'car vulpea-db-sync--queue)))
            (should-not (gethash file2 vulpea-db-sync--queue-set))
            (should-not (gethash file2 vulpea-db-sync--force-set))
            ;; The tail pointer survived the purge: appending still works
            (vulpea-db-sync--enqueue (expand-file-name "more.org" dir1))
            (should (= 2 (length vulpea-db-sync--queue))))
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir1 t)
        (delete-directory dir2 t)))))

(ert-deftest vulpea-db-sync-remove-directory-keeps-nested-remaining-root ()
  "Removing a parent keeps rows and watchers of a nested remaining root."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((parent (make-temp-file "vulpea-rm-parent-" t))
           (child (expand-file-name "child" parent))
           (file-parent (expand-file-name "top.org" parent))
           (file-child (expand-file-name "kept.org" child))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list parent child))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--poll-timer nil))
      (unwind-protect
          (progn
            (make-directory child t)
            (with-temp-file file-parent
              (insert ":PROPERTIES:\n:ID: top\n:END:\n#+TITLE: Top\n"))
            (with-temp-file file-child
              (insert ":PROPERTIES:\n:ID: kept\n:END:\n#+TITLE: Kept\n"))
            (vulpea-db-update-file file-parent)
            (vulpea-db-update-file file-child)
            ;; Watching the parent covers the child recursively
            (vulpea-db-sync--watch-directory parent)
            (should (assoc child vulpea-db-sync--watchers))
            (vulpea-db-sync-remove-directory parent)
            (should (equal (list child) vulpea-db-sync-directories))
            ;; The nested remaining root is still watched, the parent is not
            (should (assoc child vulpea-db-sync--watchers))
            (should-not (assoc parent vulpea-db-sync--watchers))
            ;; Its rows survive, the parent's rows are gone
            (should (vulpea-db-get-by-id "kept"))
            (should-not (vulpea-db-get-by-id "top")))
        (dolist (entry vulpea-db-sync--watchers)
          (ignore-errors (file-notify-rm-watch (cdr entry))))
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory parent t)))))

(ert-deftest vulpea-db-sync-remove-directory-relaunches-fswatch ()
  "With fswatch running, removing relaunches it without the directory.
Removing the last directory stops fswatch instead."
  (skip-unless (executable-find "fswatch"))
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir1 (make-temp-file "vulpea-rm-fsw1-" t))
           (dir2 (make-temp-file "vulpea-rm-fsw2-" t))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method 'fswatch)
           (vulpea-db-sync-directories (list dir1 dir2))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--fswatch-buffer "")
           (vulpea-db-sync--poll-timer nil))
      (unwind-protect
          (progn
            (vulpea-db-sync--setup-fswatch)
            (let ((old vulpea-db-sync--fswatch-process))
              (should (process-live-p old))
              (vulpea-db-sync-remove-directory dir2)
              (should (process-live-p vulpea-db-sync--fswatch-process))
              (should-not (eq old vulpea-db-sync--fswatch-process))
              (let ((cmd (process-command vulpea-db-sync--fswatch-process)))
                (should (member dir1 cmd))
                (should-not (member dir2 cmd))
                (should-not (member (file-name-as-directory dir2) cmd))))
            ;; Removing the last directory leaves nothing to watch
            (vulpea-db-sync-remove-directory dir1)
            (should-not vulpea-db-sync-directories)
            (should-not vulpea-db-sync--fswatch-process))
        (vulpea-db-sync--stop-external-monitoring)
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir1 t)
        (delete-directory dir2 t)))))

(ert-deftest vulpea-db-sync-remove-directory-purges-poll-cache ()
  "With polling active, removing drops cached attributes under the directory.
Removing the last directory stops polling entirely."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir1 (make-temp-file "vulpea-rm-poll1-" t))
           (dir2 (make-temp-file "vulpea-rm-poll2-" t))
           (file1 (expand-file-name "keep.org" dir1))
           (file2 (expand-file-name "drop.org" dir2))
           (vulpea-db-autosync-mode t)
           (vulpea-db-async-extraction nil)
           (vulpea-db-sync-external-method 'poll)
           (vulpea-db-sync-directories (list dir1 dir2))
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--fswatch-process nil)
           (vulpea-db-sync--fswatch-restart-timer nil)
           (vulpea-db-sync--poll-timer nil)
           (vulpea-db-sync--file-attributes (make-hash-table :test 'equal)))
      (unwind-protect
          (progn
            (with-temp-file file1
              (insert ":PROPERTIES:\n:ID: poll-keep\n:END:\n#+TITLE: Keep\n"))
            (with-temp-file file2
              (insert ":PROPERTIES:\n:ID: poll-drop\n:END:\n#+TITLE: Drop\n"))
            (vulpea-db-sync--setup-polling)
            ;; The first poll records the baseline
            (vulpea-db-sync--check-external-changes-with-files
             (list file1 file2))
            (should (gethash file2 vulpea-db-sync--file-attributes))
            (vulpea-db-sync-remove-directory dir2)
            ;; The next tick must not report DIR2's files as deletions
            (should-not (gethash file2 vulpea-db-sync--file-attributes))
            (should (gethash file1 vulpea-db-sync--file-attributes))
            (should vulpea-db-sync--poll-timer)
            ;; Removing the last directory leaves nothing to poll
            (vulpea-db-sync-remove-directory dir1)
            (should-not vulpea-db-sync--poll-timer))
        (vulpea-db-sync--stop-external-monitoring)
        (when vulpea-db-sync--timer (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir1 t)
        (delete-directory dir2 t)))))

;;; Sync directory lookup

(ert-deftest vulpea-db-sync-directory-of-finds-corpus ()
  "A path inside a sync directory resolves to that directory."
  (let* ((root (file-truename (make-temp-file "vulpea-test-" t)))
         (a (expand-file-name "a" root))
         (b (expand-file-name "b" root)))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "daily" a) t)
          (make-directory b t)
          (let ((vulpea-db-sync-directories (list a b)))
            (should (equal (vulpea-db-sync-directory-of
                            (expand-file-name "daily/note.org" a))
                           a))
            (should (equal (vulpea-db-sync-directory-of b) b))
            (should (null (vulpea-db-sync-directory-of root)))))
      (delete-directory root t))))

(ert-deftest vulpea-db-sync-directory-of-innermost-wins ()
  "With nested sync directories the innermost one is returned."
  (let* ((root (file-truename (make-temp-file "vulpea-test-" t)))
         (inner (expand-file-name "inner" root)))
    (unwind-protect
        (progn
          (make-directory inner t)
          (let ((vulpea-db-sync-directories (list root inner)))
            (should (equal (vulpea-db-sync-directory-of
                            (expand-file-name "note.org" inner))
                           inner))))
      (delete-directory root t))))

(ert-deftest vulpea-db-sync-directory-of-matches-through-symlink ()
  "A corpus reached through a symlink matches from either side."
  (let* ((root (file-truename (make-temp-file "vulpea-test-" t)))
         (real (expand-file-name "real" root))
         (link (expand-file-name "link" root)))
    (unwind-protect
        (progn
          (make-directory real t)
          (make-symbolic-link real link)
          ;; Corpus spelled as the real directory, path through the link.
          (let ((vulpea-db-sync-directories (list real)))
            (should (equal (vulpea-db-sync-directory-of
                            (expand-file-name "note.org" link))
                           real)))
          ;; Corpus spelled as the link, path through the real directory.
          (let ((vulpea-db-sync-directories (list link)))
            (should (equal (vulpea-db-sync-directory-of
                            (expand-file-name "note.org" real))
                           link))))
      (delete-directory root t))))

(ert-deftest vulpea-db-sync-directory-of-defaults-to-default-directory ()
  "Without PATH the lookup uses `default-directory'."
  (let ((root (file-truename (make-temp-file "vulpea-test-" t))))
    (unwind-protect
        (let ((vulpea-db-sync-directories (list root))
              (default-directory root))
          (should (equal (vulpea-db-sync-directory-of) root)))
      (delete-directory root t))))

;;; Queue cost per file

(ert-deftest vulpea-db-sync-enqueue-arms-timer-once-per-burst ()
  "Enqueueing a burst of files arms the batch timer once.
A scan enqueues every file it finds in one go; cancelling and
re-creating the timer for each of them is pure overhead."
  (let ((vulpea-db-sync--queue nil)
        (vulpea-db-sync--queue-tail nil)
        (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
        (vulpea-db-sync--timer nil)
        (arms 0))
    (unwind-protect
        (cl-letf* ((orig (symbol-function 'run-with-timer))
                   ((symbol-function 'run-with-timer)
                    (lambda (&rest args)
                      (setq arms (1+ arms))
                      (apply orig args))))
          (dotimes (i 100)
            (vulpea-db-sync--enqueue (format "/tmp/burst-%d.org" i)))
          (should (= arms 1))
          (should (= (length vulpea-db-sync--queue) 100))
          ;; Once that timer is gone, the next file arms a new one
          (cancel-timer vulpea-db-sync--timer)
          (vulpea-db-sync--enqueue "/tmp/burst-late.org")
          (should (= arms 2))
          (should (memq vulpea-db-sync--timer timer-list)))
      (when vulpea-db-sync--timer
        (cancel-timer vulpea-db-sync--timer)))))

(ert-deftest vulpea-db-sync-configured-path-follows-directory-changes ()
  "Re-spelling sees changes to `vulpea-db-sync-directories'.
Including a list edited in place, which fires no watcher."
  (let* ((root (file-truename (make-temp-file "vulpea-test-" t)))
         (real (expand-file-name "real" root))
         (link (expand-file-name "link" root))
         (file (expand-file-name "note.org" real)))
    (make-directory real)
    (make-symbolic-link real link)
    (unwind-protect
        (progn
          (let ((vulpea-db-sync-directories (list link)))
            (should (equal (vulpea-db-sync--configured-path file)
                           (expand-file-name "note.org" link))))
          (let ((vulpea-db-sync-directories (list real)))
            (should (equal (vulpea-db-sync--configured-path file) file))
            (setcar vulpea-db-sync-directories link)
            (should (equal (vulpea-db-sync--configured-path file)
                           (expand-file-name "note.org" link)))))
      (delete-directory root t))))

(defun vulpea-db-sync-test--make-org-files (dir n)
  "Create N org files with ids in DIR and return their paths in order."
  (let (paths)
    (dotimes (i n)
      (let ((path (expand-file-name (format "note-%03d.org" i) dir)))
        (with-temp-file path
          (insert (format ":PROPERTIES:\n:ID: window-%d\n:END:\n#+title: W%d\n"
                          i i)))
        (push path paths)))
    (nreverse paths)))

(ert-deftest vulpea-db-sync-dispatch-stays-within-worker-window ()
  "A batch takes only what the worker window has room for.
Files that do not fit stay queued where they were, in order, with
their force marks: taking them out only to check and enqueue them
again on every retry cost the main thread more than the dispatch.
A nearly full window is left to drain before the next batch, so
batches do not shrink to a file or two."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-window-" t))
           (paths (vulpea-db-sync-test--make-org-files dir 30))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-async-extraction t)
           (vulpea-db-async-extraction-threshold nil)
           (vulpea-db-sync-batch-size 100)
           (vulpea-db-sync-verbose nil)
           (vulpea-db-worker-max-in-flight 10)
           (vulpea-db-worker--in-flight-count 0)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--processing nil)
           (vulpea-db-sync--queue-total 0)
           (vulpea-db-sync--processed-total 0)
           (vulpea-db-sync--updated-total 0)
           (vulpea-db-sync--sync-start-time nil)
           (vulpea-db-sync--async-dispatched 0)
           (vulpea-db-sync--async-applied 0)
           (vulpea-db-sync--async-unchanged 0)
           (vulpea-db-sync--async-completed 0)
           (vulpea-db-sync--async-start-time nil)
           (vulpea-db-sync--announced nil)
           (forced (nth 25 paths))
           (dispatched nil)
           (checks 0)
           (enqueues 0))
      (unwind-protect
          (progn
            (dolist (path paths)
              (vulpea-db-sync--enqueue path))
            (vulpea-db-sync--enqueue forced 'force)
            (cl-letf* ((orig-check (symbol-function
                                    'vulpea-db-worker-should-handle-p))
                       (orig-enqueue (symbol-function 'vulpea-db-sync--enqueue))
                       ((symbol-function 'vulpea-db-worker-request)
                        (lambda (path &optional force)
                          (push (cons path force) dispatched)
                          (setq vulpea-db-worker--in-flight-count
                                (1+ vulpea-db-worker--in-flight-count))))
                       ((symbol-function 'vulpea-db-worker-refresh-if-changed)
                        #'ignore)
                       ((symbol-function 'vulpea-db-worker-should-handle-p)
                        (lambda (path)
                          (setq checks (1+ checks))
                          (funcall orig-check path)))
                       ((symbol-function 'vulpea-db-sync--enqueue)
                        (lambda (&rest args)
                          (setq enqueues (1+ enqueues))
                          (apply orig-enqueue args))))
              (vulpea-db-sync--process-queue)
              (should (equal (mapcar #'car (reverse dispatched))
                             (seq-take paths 10)))
              (should (= checks 10))
              (should (= enqueues 0))
              (should (equal (mapcar #'car vulpea-db-sync--queue)
                             (seq-drop paths 10)))
              (should (= (hash-table-count vulpea-db-sync--queue-set) 20))
              (should (gethash forced vulpea-db-sync--force-set))
              ;; Full window: nothing is taken
              (vulpea-db-sync--process-queue)
              (should (= (length dispatched) 10))
              ;; Less than half the window free: still nothing
              (setq vulpea-db-worker--in-flight-count 6)
              (vulpea-db-sync--process-queue)
              (should (= (length dispatched) 10))
              ;; Half free: the batch fills the window again
              (setq vulpea-db-worker--in-flight-count 5)
              (vulpea-db-sync--process-queue)
              (should (equal (mapcar #'car (reverse dispatched))
                             (seq-take paths 15)))
              ;; The queue tail survived: a new file goes last
              (let ((late (expand-file-name "late.org" dir)))
                (with-temp-file late
                  (insert ":PROPERTIES:\n:ID: window-late\n:END:\n"))
                (vulpea-db-sync--enqueue late)
                (should (equal (car (car (last vulpea-db-sync--queue))) late))
                (should (eq (last vulpea-db-sync--queue)
                            vulpea-db-sync--queue-tail)))
              ;; Everything else goes out in order, the force mark
              ;; with its file
              (setq vulpea-db-worker--in-flight-count 0)
              (vulpea-db-sync--process-queue)
              (setq vulpea-db-worker--in-flight-count 0)
              (vulpea-db-sync--process-queue)
              (setq vulpea-db-worker--in-flight-count 0)
              (vulpea-db-sync--process-queue)
              (should (equal (mapcar #'car (reverse dispatched))
                             (append paths
                                     (list (expand-file-name "late.org" dir)))))
              (should (cdr (assoc forced dispatched)))
              (should-not (seq-some #'cdr (remove (assoc forced dispatched)
                                                  dispatched)))
              (should-not vulpea-db-sync--queue)))
        (when vulpea-db-sync--timer
          (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir t)))))

(ert-deftest vulpea-db-sync-dispatch-skips-vanished-files ()
  "A queued file deleted before dispatch is neither sent nor counted."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((dir (make-temp-file "vulpea-vanish-" t))
           (paths (vulpea-db-sync-test--make-org-files dir 3))
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-async-extraction t)
           (vulpea-db-async-extraction-threshold nil)
           (vulpea-db-sync-verbose nil)
           (vulpea-db-worker--in-flight-count 0)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
           (vulpea-db-sync--force-set (make-hash-table :test 'equal))
           (vulpea-db-sync--timer nil)
           (vulpea-db-sync--processing nil)
           (vulpea-db-sync--queue-total 0)
           (vulpea-db-sync--processed-total 0)
           (vulpea-db-sync--updated-total 0)
           (vulpea-db-sync--sync-start-time nil)
           (vulpea-db-sync--async-dispatched 0)
           (vulpea-db-sync--async-applied 0)
           (vulpea-db-sync--async-unchanged 0)
           (vulpea-db-sync--async-completed 0)
           (vulpea-db-sync--async-start-time nil)
           (vulpea-db-sync--announced nil)
           (dispatched nil)
           (registered nil))
      (unwind-protect
          (progn
            (dolist (path paths)
              (vulpea-db-sync--enqueue path))
            (delete-file (nth 1 paths))
            (cl-letf (((symbol-function 'vulpea-db-worker-request)
                       (lambda (path &optional _force)
                         (push path dispatched)))
                      ((symbol-function 'vulpea-db-worker-refresh-if-changed)
                       #'ignore)
                      ((symbol-function 'vulpea-db-sync--register-org-ids-for)
                       (lambda (unchanged) (setq registered unchanged))))
              (vulpea-db-sync--process-queue))
            (should (equal (reverse dispatched)
                           (list (nth 0 paths) (nth 2 paths))))
            (should-not registered)
            (should (= vulpea-db-sync--async-dispatched 2)))
        (when vulpea-db-sync--timer
          (cancel-timer vulpea-db-sync--timer))
        (delete-directory dir t)))))

;;; In-Emacs save tests

(defmacro vulpea-db-sync-test--with-saved-note (bindings &rest body)
  "Run BODY with a sync root and a buffer visiting a note in it.
BINDINGS names the root, the note path and its buffer, as
\(ROOT PATH BUFFER).  The queue, its timer and the save stamps are
fresh for BODY."
  (declare (indent 1))
  (pcase-let ((`(,root ,path ,buffer) bindings))
    `(let* ((,root (file-name-as-directory
                    (make-temp-file "vulpea-save-" t)))
            (,path (expand-file-name "note.org" ,root))
            (vulpea-db-sync-directories (list ,root))
            (vulpea-db-sync--queue nil)
            (vulpea-db-sync--queue-tail nil)
            (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
            (vulpea-db-sync--saved-stamps (make-hash-table :test 'equal))
            (vulpea-db-sync--timer nil)
            (vulpea-db-sync--file-attributes (make-hash-table :test 'equal))
            (,buffer nil))
       (unwind-protect
           (progn
             (with-temp-file ,path
               (insert ":PROPERTIES:\n:ID: saved-note\n:END:\n#+TITLE: Saved\n"))
             (setq ,buffer (find-file-noselect ,path))
             ,@body)
         (when vulpea-db-sync--timer
           (cancel-timer vulpea-db-sync--timer))
         (when (buffer-live-p ,buffer)
           (with-current-buffer ,buffer
             (set-buffer-modified-p nil))
           (kill-buffer ,buffer))
         (delete-directory ,root t)))))

(defun vulpea-db-sync-test--save (buffer text)
  "Append TEXT to BUFFER and save it with the save hook in place."
  (with-current-buffer buffer
    (goto-char (point-max))
    (insert text)
    (let ((after-save-hook (list #'vulpea-db-sync--after-save)))
      (save-buffer))))

(ert-deftest vulpea-db-sync-after-save-enqueues-tracked-file ()
  "Saving a note in Emacs queues it without waiting for a watcher."
  (vulpea-db-sync-test--with-saved-note (_root path buffer)
    (vulpea-db-sync-test--save buffer "\nMore.\n")
    (should (equal (mapcar #'car vulpea-db-sync--queue) (list path)))
    (should vulpea-db-sync--timer)))

(ert-deftest vulpea-db-sync-after-save-ignores-untracked-files ()
  "Saves outside the sync roots, and of non-note files, queue nothing."
  (vulpea-db-sync-test--with-saved-note (root _path _buffer)
    (let* ((outside (make-temp-file "vulpea-save-outside-" t))
           (foreign (expand-file-name "note.org" outside))
           (text (expand-file-name "notes.txt" root))
           (hidden (expand-file-name ".hidden/note.org" root))
           buffers)
      (unwind-protect
          (progn
            (make-directory (file-name-directory hidden))
            (dolist (file (list foreign text hidden))
              (with-temp-file file (insert "x\n"))
              (let ((buffer (find-file-noselect file)))
                (push buffer buffers)
                (vulpea-db-sync-test--save buffer "y\n")))
            (should-not vulpea-db-sync--queue)
            (should (hash-table-empty-p vulpea-db-sync--saved-stamps)))
        (dolist (buffer buffers)
          (kill-buffer buffer))
        (delete-directory outside t)))))

(ert-deftest vulpea-db-sync-after-save-respells-truename-buffers ()
  "A buffer visiting a note through a root's truename queues the configured path."
  (let* ((base (make-temp-file "vulpea-save-symroot-" t))
         (real (expand-file-name "real" base))
         (link (expand-file-name "link" base))
         (vulpea-db-sync-directories (list link))
         (vulpea-db-sync--queue nil)
         (vulpea-db-sync--queue-tail nil)
         (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
         (vulpea-db-sync--saved-stamps (make-hash-table :test 'equal))
         (vulpea-db-sync--timer nil)
         buffer)
    (unwind-protect
        (progn
          (make-directory real)
          (make-symbolic-link real link)
          (with-temp-file (expand-file-name "note.org" real)
            (insert "#+TITLE: Note\n"))
          (setq buffer (find-file-noselect
                        (expand-file-name "note.org" (file-truename link))))
          (vulpea-db-sync-test--save buffer "More.\n")
          (should (equal (mapcar #'car vulpea-db-sync--queue)
                         (list (expand-file-name "note.org" link)))))
      (when vulpea-db-sync--timer
        (cancel-timer vulpea-db-sync--timer))
      (when buffer (kill-buffer buffer))
      (delete-directory base t))))

(ert-deftest vulpea-db-sync-fswatch-skips-echo-of-save ()
  "The fswatch event for a save that was already queued is dropped.

Without this the worker would parse the file a second time whenever
the event arrives while the first parse is still in flight."
  (vulpea-db-sync-test--with-saved-note (_root path buffer)
    (vulpea-db-sync-test--save buffer "\nMore.\n")
    ;; The save's entry was taken by the queue processor
    (vulpea-db-sync--drop-from-queue path)
    (vulpea-db-sync--fswatch-filter nil (format "%s|||Updated\n" path))
    (vulpea-db-sync--fswatch-filter nil (format "%s|||Updated\n" path))
    (should-not vulpea-db-sync--queue)))

(ert-deftest vulpea-db-sync-fswatch-queues-change-after-save ()
  "A change made after the save, outside Emacs, is still queued."
  (vulpea-db-sync-test--with-saved-note (_root path buffer)
    (vulpea-db-sync-test--save buffer "\nMore.\n")
    (vulpea-db-sync--drop-from-queue path)
    ;; Size changes, so the stamp differs whatever the mtime resolution
    (write-region "Appended elsewhere.\n" nil path 'append)
    (vulpea-db-sync--fswatch-filter nil (format "%s|||Updated\n" path))
    (should (equal (mapcar #'car vulpea-db-sync--queue) (list path)))
    (should-not (gethash path vulpea-db-sync--saved-stamps))))

(ert-deftest vulpea-db-sync-file-notify-skips-echo-of-save ()
  "The filenotify event for a save that was already queued is dropped."
  (vulpea-db-sync-test--with-saved-note (_root path buffer)
    (vulpea-db-sync-test--save buffer "\nMore.\n")
    (vulpea-db-sync--drop-from-queue path)
    (vulpea-db-sync--file-notify-callback (list nil 'changed path))
    (should-not vulpea-db-sync--queue)))

(ert-deftest vulpea-db-sync-polling-skips-echo-of-save ()
  "The polling pass that sees a save that was already queued drops it."
  (vulpea-db-sync-test--with-saved-note (root path buffer)
    (vulpea-db-sync--update-file-attributes-cache)
    (sleep-for 0.1)
    (vulpea-db-sync-test--save buffer "\nMore.\n")
    (vulpea-db-sync--drop-from-queue path)
    (vulpea-db-sync--check-external-changes-with-files
     (vulpea-db-sync--list-org-files root))
    (should-not vulpea-db-sync--queue)))

(ert-deftest vulpea-db-sync-stop-removes-save-hook ()
  "Autosync installs the save hook and removes it, with the stamps, on stop."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (vulpea-test--insert-test-note "save-hook-note" "Note")
    (let* ((dir (make-temp-file "vulpea-save-hook-" t))
           (vulpea-db-sync-scan-on-enable nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-directories (list dir))
           (vulpea-db-sync--idle-timer nil)
           (vulpea-db-sync--watchers nil)
           (vulpea-db-sync--saved-stamps (make-hash-table :test 'equal))
           (after-save-hook nil))
      (unwind-protect
          (progn
            (vulpea-db-sync--start)
            (should (memq #'vulpea-db-sync--after-save after-save-hook))
            (puthash "/x.org" '(0 . 0) vulpea-db-sync--saved-stamps)
            (vulpea-db-sync--stop)
            (should-not (memq #'vulpea-db-sync--after-save after-save-hook))
            (should (hash-table-empty-p vulpea-db-sync--saved-stamps)))
        (vulpea-db-sync--stop)
        (delete-directory dir t)))))

;;; Unreachable sync roots (vulpea#481)
;;
;; A sync directory can be missing: a typo, an unplugged disk, a
;; network mount that is down.  It must not affect the others, and it
;; has to be picked up when it comes back.

(defvar vulpea-db-sync-test--warnings nil
  "Messages of the warnings shown, last one first.")

(defun vulpea-db-sync-test--write-root-note (dir name)
  "Write a note called NAME, which is also its id, to DIR."
  (let ((path (expand-file-name (concat name ".org") dir)))
    (with-temp-file path
      (insert ":PROPERTIES:\n:ID: " name "\n:END:\n#+TITLE: " name "\n"))
    path))

(defun vulpea-db-sync-test--wait-until (pred)
  "Process events and the sync queue until PRED returns non-nil.
Events are read, since a pending file notification keeps process
sentinels from running in batch mode."
  (let ((deadline (+ (float-time) 10)))
    (while (and (not (funcall pred)) (< (float-time) deadline))
      (read-event nil nil 0.05)
      (vulpea-db-sync--process-queue))
    (should (funcall pred))))

(defmacro vulpea-db-sync-test--with-roots (&rest body)
  "Run BODY with an existing root GOOD and a missing root GONE.
GONE is configured first.  Warnings end up in
`vulpea-db-sync-test--warnings'."
  (declare (indent 0))
  `(vulpea-test--with-temp-db
     (vulpea-db)
     (let* ((base (file-truename (make-temp-file "vulpea-roots-" t)))
            (good (file-name-as-directory (expand-file-name "good" base)))
            (gone (file-name-as-directory (expand-file-name "gone" base)))
            (vulpea-db-sync-directories (list gone good))
            (vulpea-db-sync-external-method nil)
            (vulpea-db-sync-scan-on-enable 'background)
            (vulpea-db-sync-root-check-interval 1000)
            (vulpea-db-async-extraction nil)
            (vulpea-db-sync--idle-timer nil)
            (vulpea-db-sync--watchers nil)
            (vulpea-db-sync--root-timer nil)
            (vulpea-db-sync--root-devices nil)
            (vulpea-db-sync--reported-roots nil)
            (vulpea-db-sync--complained-roots nil)
            (vulpea-db-sync--incomplete-roots nil)
            (vulpea-db-sync--queue nil)
            (vulpea-db-sync--queue-tail nil)
            (vulpea-db-sync--queue-set (make-hash-table :test 'equal))
            (vulpea-db-sync--file-attributes (make-hash-table :test 'equal))
            (vulpea-db--schema-rebuilt nil)
            (vulpea-db--settings-changed nil)
            (vulpea-db--parser-changed nil)
            (vulpea-db--plugin-schema-changed nil)
            (vulpea-db-autosync-mode t)
            (vulpea-db-sync-test--warnings nil))
       (make-directory good)
       (cl-letf (((symbol-function 'display-warning)
                  (lambda (_type message &rest _)
                    (push message vulpea-db-sync-test--warnings))))
         (unwind-protect
             (progn ,@body)
           (vulpea-db-sync--stop)
           (delete-directory base t))))))

(defun vulpea-db-sync-test--start-with-missing-root (good)
  "Start autosync over GOOD and a missing root and check GOOD is synced."
  (let ((deleted (vulpea-db-sync-test--write-root-note good "deleted")))
    (vulpea-db-update-file deleted)
    (delete-file deleted)
    (vulpea-db-sync-test--write-root-note good "added")
    (vulpea-db-sync--start)
    (vulpea-db-sync-test--wait-until
     (lambda () (and (vulpea-db-get-by-id "added")
                     (not (vulpea-db-get-by-id "deleted")))))
    (should (= 1 (length vulpea-db-sync-test--warnings)))
    (should (string-search "gone" (car vulpea-db-sync-test--warnings)))))

(ert-deftest vulpea-db-sync-missing-root-background-start ()
  "A missing root does not stop the startup scan of the others."
  (vulpea-db-sync-test--with-roots
    (vulpea-db-sync-test--start-with-missing-root good)))

(ert-deftest vulpea-db-sync-missing-root-blocking-start ()
  "A missing root does not break a blocking start."
  (vulpea-db-sync-test--with-roots
    (setq vulpea-db-sync-scan-on-enable 'blocking)
    (vulpea-db-sync-test--start-with-missing-root good)))

(ert-deftest vulpea-db-sync-missing-root-migration ()
  "A missing root does not break the re-index after an upgrade."
  (vulpea-db-sync-test--with-roots
    (setq vulpea-db--parser-changed t)
    (vulpea-db-sync-test--start-with-missing-root good)))

(ert-deftest vulpea-db-sync-missing-root-polling-start ()
  "Polling reports a missing root once and keeps polling the others."
  (vulpea-db-sync-test--with-roots
    (setq vulpea-db-sync-external-method 'poll)
    (vulpea-db-sync-test--start-with-missing-root good)
    (dotimes (_ 2)
      (vulpea-db-sync--check-external-changes)
      (vulpea-db-sync-test--wait-until
       (lambda () (not vulpea-db-sync--poll-scan-in-progress)))
      (setq vulpea-db-sync--poll-not-before 0))
    (vulpea-db-sync-test--write-root-note good "later")
    (vulpea-db-sync--check-external-changes)
    (vulpea-db-sync-test--wait-until
     (lambda () (vulpea-db-get-by-id "later")))
    (should (= 1 (length vulpea-db-sync-test--warnings)))))

(ert-deftest vulpea-db-sync-missing-root-full-scan ()
  "A full scan skips a missing root and says so every time."
  (vulpea-db-sync-test--with-roots
    (setq vulpea-db-autosync-mode nil)
    (vulpea-db-sync-test--write-root-note good "a")
    (vulpea-db-sync-full-scan)
    (should (vulpea-db-get-by-id "a"))
    (vulpea-db-sync-full-scan 'force)
    (should (= 2 (length vulpea-db-sync-test--warnings)))))

(ert-deftest vulpea-db-sync-scan-files-async-only-missing-roots ()
  "The callback runs even when there is no directory to list."
  (should-not (vulpea-db-sync-test--scan-async '("/nonexistent/vulpea/"))))

(ert-deftest vulpea-db-sync-scan-files-async-failed-listing ()
  "A listing that exits with an error does not stop the next one.
What it printed is used, and the directory counts as incomplete."
  (let* ((dirs (list (make-temp-file "vulpea-fail-" t)
                     (make-temp-file "vulpea-fail-" t)))
         (vulpea-db-sync--incomplete-roots nil)
         (vulpea-db-sync--complained-roots nil))
    (unwind-protect
        (cl-letf (((symbol-function 'vulpea-db-sync--scan-command)
                   (lambda (dir)
                     (list "sh" "-c" "echo oops; echo \"$0/a.org\"; exit $1"
                           dir (if (equal dir (car dirs)) "1" "0")))))
          (should (equal (vulpea-db-sync-test--scan-async dirs)
                         (mapcar (lambda (dir) (concat dir "/a.org")) dirs)))
          (should (equal vulpea-db-sync--incomplete-roots
                         (list (car dirs)))))
      (dolist (dir dirs) (delete-directory dir t)))))

(ert-deftest vulpea-db-sync-scan-files-async-from-lost-directory ()
  "The listing starts from a buffer whose directory is gone."
  (let ((dir (make-temp-file "vulpea-lost-" t)))
    (unwind-protect
        (let ((path (vulpea-db-sync-test--write-root-note dir "a"))
              (default-directory "/nonexistent/vulpea/"))
          (should (equal (vulpea-db-sync-test--scan-async (list dir))
                         (list path))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-cancel-scan-drops-callback ()
  "A cancelled listing neither continues nor calls back."
  (let ((dir (make-temp-file "vulpea-cancel-" t))
        (called nil))
    (unwind-protect
        (cl-letf (((symbol-function 'vulpea-db-sync--scan-command)
                   (lambda (_) (list "sleep" "10"))))
          (vulpea-db-sync--scan-files-async
           (list dir dir) (lambda (_) (setq called t)))
          (vulpea-db-sync--cancel-scan)
          (accept-process-output nil 0.1)
          (should-not (get-process "vulpea-scan"))
          (should-not called))
      (delete-directory dir t))))

(ert-deftest vulpea-db-sync-polling-keeps-files-of-lost-root ()
  "A poll does not take an unreachable root for deleted files."
  (vulpea-db-sync-test--with-roots
    (make-directory gone)
    (let ((away (vulpea-db-sync-test--write-root-note gone "away"))
          (deleted (vulpea-db-sync-test--write-root-note good "deleted")))
      (vulpea-db-update-file away)
      (vulpea-db-update-file deleted)
      (vulpea-db-sync--update-file-attributes-cache)
      (rename-file (directory-file-name gone) (expand-file-name "x" base))
      (delete-file deleted)
      (vulpea-db-sync--check-external-changes-with-files nil)
      (should (vulpea-db-get-by-id "away"))
      (should-not (vulpea-db-get-by-id "deleted")))))

(ert-deftest vulpea-db-sync-polling-rechecks-incomplete-listing ()
  "A file missing from an incomplete listing is looked up on disk."
  (vulpea-db-sync-test--with-roots
    (let ((present (vulpea-db-sync-test--write-root-note good "present"))
          (deleted (vulpea-db-sync-test--write-root-note good "deleted")))
      (vulpea-db-update-file present)
      (vulpea-db-update-file deleted)
      (vulpea-db-sync--update-file-attributes-cache)
      (delete-file deleted)
      (setq vulpea-db-sync--incomplete-roots (list good))
      (vulpea-db-sync--check-external-changes-with-files nil)
      (should (vulpea-db-get-by-id "present"))
      (should-not (vulpea-db-get-by-id "deleted")))))

(ert-deftest vulpea-db-sync-cleanup-announces-lost-root ()
  "Removing every row of a root is announced, even when not verbose."
  (vulpea-db-sync-test--with-roots
    (make-directory gone)
    (vulpea-db-update-file (vulpea-db-sync-test--write-root-note gone "a"))
    (vulpea-db-update-file (vulpea-db-sync-test--write-root-note gone "b"))
    (vulpea-db-update-file (vulpea-db-sync-test--write-root-note good "c"))
    (delete-directory gone t)
    (let ((vulpea-db-sync-verbose nil)
          (messages nil))
      (cl-letf (((symbol-function 'message)
                 (lambda (format &rest args)
                   (push (apply #'format-message format args) messages))))
        (should (= 2 (vulpea-db-sync--cleanup-deleted-files))))
      (should (= 1 (length messages)))
      (should (string-search "all 2 files under" (car messages)))
      (should (string-search "unreachable" (car messages))))))

(ert-deftest vulpea-db-sync-check-roots-picks-up-returned-root ()
  "A root that appears later is watched and indexed."
  (vulpea-db-sync-test--with-roots
    (vulpea-db-sync--start)
    (vulpea-db-sync-test--wait-until
     (lambda () (not (get-process "vulpea-scan"))))
    (make-directory gone)
    (vulpea-db-sync-test--write-root-note gone "back")
    (vulpea-db-sync--check-roots)
    (vulpea-db-sync-test--wait-until
     (lambda () (vulpea-db-get-by-id "back")))
    (should (assoc gone vulpea-db-sync--watchers))
    (should-not vulpea-db-sync--reported-roots)
    ;; Going away again is a new event, reported once
    (delete-directory gone t)
    (vulpea-db-sync--check-roots)
    (vulpea-db-sync--check-roots)
    (should (= 2 (length vulpea-db-sync-test--warnings)))))

(ert-deftest vulpea-db-sync-check-roots-notices-remount ()
  "A volume mounted over an existing directory is picked up.
Files deleted while it was away are dropped, but an empty directory
drops nothing: its volume may be the one that is gone."
  (vulpea-db-sync-test--with-roots
    (make-directory gone)
    (vulpea-db-sync--start)
    (vulpea-db-sync-test--wait-until
     (lambda () (not (get-process "vulpea-scan"))))
    (let ((kept (vulpea-db-sync-test--write-root-note gone "kept"))
          (deleted (vulpea-db-sync-test--write-root-note gone "deleted"))
          (device 1)
          (remount nil))
      (setq remount
            (lambda ()
              (setq device (1+ device))
              (vulpea-db-sync--check-roots)
              (should (get-process "vulpea-scan"))
              (vulpea-db-sync-test--wait-until
               (lambda () (not (get-process "vulpea-scan"))))))
      (vulpea-db-update-file kept)
      (vulpea-db-update-file deleted)
      (cl-letf (((symbol-function 'vulpea-db-sync--root-device)
                 (lambda (dir) (if (equal dir gone) device 0)))
                ;; The watcher would report the deletions below by itself
                ((symbol-function 'vulpea-db-sync--watch-root) #'ignore))
        (vulpea-db-sync--update-root-devices)
        (delete-file kept)
        (delete-file deleted)
        (funcall remount)
        (should (vulpea-db-get-by-id "kept"))
        (should (vulpea-db-get-by-id "deleted"))
        (vulpea-db-sync-test--write-root-note gone "kept")
        (funcall remount)
        (should (vulpea-db-get-by-id "kept"))
        (should-not (vulpea-db-get-by-id "deleted"))))))

(ert-deftest vulpea-db-sync-check-roots-starts-monitoring ()
  "External monitoring starts once the only root appears."
  (vulpea-db-sync-test--with-roots
    (setq vulpea-db-sync-directories (list gone)
          vulpea-db-sync-external-method 'poll)
    (vulpea-db-sync--start)
    (should-not vulpea-db-sync--poll-timer)
    (make-directory gone)
    (vulpea-db-sync--check-roots)
    (should vulpea-db-sync--poll-timer)))

(ert-deftest vulpea-db-sync-unreadable-directories-do-not-break-others ()
  "Neither an unreadable root nor an unreadable subdirectory is an error."
  (skip-unless (/= 0 (user-uid)))
  (vulpea-db-sync-test--with-roots
    (let ((sub (expand-file-name "lost+found" good)))
      (make-directory gone)
      (make-directory sub)
      (vulpea-db-sync-test--write-root-note good "a")
      (unwind-protect
          (progn
            (set-file-modes gone #o111)
            (set-file-modes sub 0)
            (setq vulpea-db-sync-scan-on-enable 'blocking)
            (vulpea-db-sync--start)
            (should (vulpea-db-get-by-id "a"))
            (should (assoc good vulpea-db-sync--watchers))
            (should (= 1 (length vulpea-db-sync-test--warnings)))
            (vulpea-db-sync-full-scan 'force))
        (set-file-modes gone #o755)
        (set-file-modes sub #o755)))))

(ert-deftest vulpea-db-sync-rescan-keeps-unreachable-nested-root ()
  "A returning root does not drop notes of a nested root still away."
  (vulpea-db-sync-test--with-roots
    (let ((nested (file-name-as-directory (expand-file-name "nested" good))))
      (make-directory nested)
      (setq vulpea-db-sync-directories (list good nested))
      (vulpea-db-update-file
       (vulpea-db-sync-test--write-root-note nested "away"))
      (let ((deleted (vulpea-db-sync-test--write-root-note good "deleted")))
        (vulpea-db-update-file deleted)
        (delete-file deleted))
      (vulpea-db-sync-test--write-root-note good "new")
      (delete-directory nested t)
      (vulpea-db-sync--rescan-roots (list good))
      (vulpea-db-sync-test--wait-until
       (lambda () (vulpea-db-get-by-id "new")))
      (should (vulpea-db-get-by-id "away"))
      (should-not (vulpea-db-get-by-id "deleted")))))

(ert-deftest vulpea-db-sync-rescan-skips-removed-directory ()
  "Files of a directory removed during its rescan are not indexed."
  (vulpea-db-sync-test--with-roots
    (make-directory gone)
    (vulpea-db-sync-test--write-root-note gone "removed")
    (vulpea-db-sync-test--write-root-note good "kept")
    (vulpea-db-sync--rescan-roots (list gone good))
    (setq vulpea-db-sync-directories (list good))
    (vulpea-db-sync-test--wait-until
     (lambda () (vulpea-db-get-by-id "kept")))
    (should-not (vulpea-db-get-by-id "removed"))))

(ert-deftest vulpea-db-sync-dir-locals-keep-hash-of-lost-root ()
  "The hash of a dir-locals file survives its root being away."
  (vulpea-db-sync-test--with-roots
    (make-directory gone)
    (let ((path (expand-file-name ".dir-locals.el" gone)))
      (with-temp-file path (insert "((nil . ((fill-column . 80))))"))
      (vulpea-db-sync--check-dir-locals
       (list (vulpea-db-sync-test--write-root-note gone "a")))
      (should (vulpea-db--get-dir-locals-hash path))
      (delete-directory gone t)
      (should-not (vulpea-db-sync--check-dir-locals nil))
      (should (vulpea-db--get-dir-locals-hash path)))))

(ert-deftest vulpea-db-sync-check-roots-ignores-relative-entries ()
  "A relative entry is not checked against the current buffer."
  (let ((vulpea-db-sync-directories '("notes"))
        (vulpea-db-sync--root-devices nil))
    (should-not (vulpea-db-sync--update-root-devices))
    (should-not vulpea-db-sync--root-devices)))

(provide 'vulpea-db-sync-test)
;;; vulpea-db-sync-test.el ends here
