;;; vulpea-db-worker-test.el --- Tests for the extraction worker -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2015-2026 Boris Buliga <boris@d12frosted.io>
;;
;; Author: Boris Buliga <boris@d12frosted.io>
;; Maintainer: Boris Buliga <boris@d12frosted.io>
;;
;; Created: 05 Jul 2026
;;
;; URL: https://github.com/d12frosted/vulpea
;;
;; License: GPLv3
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Tests for vulpea-db-worker.el (v2), including the async-vs-sync
;; database equivalence contract.
;;
;;; Code:

(require 'ert)
(require 'vulpea-db-worker)
(require 'vulpea-test-helpers)

(defvar org-inlinetask-min-level)

;; The adversarial corpus lives in the extract tests
(require 'vulpea-db-extract-test
         (expand-file-name "vulpea-db-extract-test.el"
                           (file-name-directory
                            (or load-file-name buffer-file-name))))

(defun vulpea-db-worker-test--wait (&optional seconds)
  "Wait up to SECONDS (default 60) until the worker is stably idle.
Idle must survive a timer drain: crash salvage re-enqueues in-flight
work through a deferred timer, so an empty in-flight list can become
busy again a moment later."
  (let ((deadline (+ (float-time) (or seconds 60)))
        (stable nil))
    (while (and (not stable) (< (float-time) deadline))
      (if (vulpea-db-worker-busy-p)
          (accept-process-output vulpea-db-worker--process 0.05)
        ;; Drain deferred timers (salvage re-enqueue), then re-check
        (sit-for 0.1)
        (setq stable (not (vulpea-db-worker-busy-p)))))
    (should-not (vulpea-db-worker-busy-p))))

(defun vulpea-db-worker-test--db-dump ()
  "Return all indexed data from the current database, ordered."
  (let ((db (vulpea-db)))
    (list
     :notes (emacsql db [:select [id level pos title properties tags
                                  aliases meta links todo priority
                                  scheduled deadline closed category
                                  outline-path attach-dir file-title
                                  created-at]
                         :from notes :order-by [(asc id)]])
     :tags (emacsql db [:select [note-id tag] :from tags
                        :order-by [(asc note-id) (asc tag)]])
     :links (emacsql db [:select [source dest type pos description]
                         :from links
                         :order-by [(asc source) (asc pos)]])
     :meta (emacsql db [:select [note-id key value] :from meta
                        :order-by [(asc note-id) (asc key) (asc value)]])
     :properties (emacsql db [:select [note-id key value] :from properties
                              :order-by [(asc note-id) (asc key)]])
     :files (emacsql db [:select [hash size] :from files
                         :order-by [(asc path)]]))))

(defmacro vulpea-db-worker-test--with-file (content &rest body)
  "Run BODY with PATH bound to a temp org file holding CONTENT.
Ensures the worker and the file are cleaned up.  The crash
bookkeeping starts clean: deaths caused by earlier tests must not
mark this test's worker broken."
  (declare (indent 1))
  `(let ((path (vulpea-test--create-temp-org-file ,content))
         (vulpea-db-worker--broken nil)
         (vulpea-db-worker--crash-times nil))
     (unwind-protect
         (progn ,@body)
       (vulpea-db-worker-stop)
       (when (file-exists-p path)
         (delete-file path)))))

(ert-deftest vulpea-db-worker-async-extraction-default ()
  "Async extraction ships enabled in extract-only mode; `full' is opt-in."
  (should (eq t (eval (car (get 'vulpea-db-async-extraction 'standard-value))
                      t))))

;;; Wire format

(ert-deftest vulpea-db-worker-print/ascii-only ()
  "The wire is ASCII, so no process coding can corrupt it.
Batch Emacs reads stdin and writes stdout in the locale's coding,
which on Windows is often a code page that cannot hold CJK, while
the session decodes the pipe as UTF-8.  Multibyte text, including a
hex digit right after an escaped character, must still read back
as the same multibyte string."
  (dolist (value (list "日本語のノート"
                       "ünïcode 1f"
                       "日a"
                       "emoji 😀"
                       '(file-node (:title "Тест" :tags ("标签") :path "/tmp/日本.org"))))
    (let ((wire (vulpea-db-worker--print value)))
      (should-not (string-match-p "[^\0-\177]" wire))
      (should (equal value (car (read-from-string wire))))
      (should (vulpea-db-worker--printable-p value)))))

;;; Settings the worker needs from libraries the session may not load

(ert-deftest vulpea-db-worker-sends-attach-settings-without-org-attach ()
  "The settings message carries org-attach options in a fresh session.
With async extraction the session may never load org-attach itself,
yet the worker needs the user's attach settings; a value set in
`with-eval-after-load' must reach it too."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (output
          (with-temp-buffer
            (apply #'call-process emacs nil t nil
                   (append
                    (list "--batch" "-Q")
                    (mapcan (lambda (dir) (list "-L" dir))
                            (seq-filter #'stringp load-path))
                    (list "--eval"
                          (prin1-to-string
                           '(progn
                              (with-eval-after-load 'org-attach
                                (setq org-attach-id-dir "custom-attach/"))
                              (require 'vulpea-db-worker)
                              (princ (format "ATTACH=%S"
                                             (alist-get
                                              'org-attach-id-dir
                                              (nth 1 (vulpea-db-worker--settings-form))))))))))
            (buffer-string))))
    (should (string-match-p "ATTACH=\"custom-attach/\"" output))))

(defun vulpea-db-worker-test--attach-path (id)
  "Map ID to an attachment path, as a user function would."
  (concat "mine/" id))

(ert-deftest vulpea-db-worker-rejects-custom-attach-path-functions ()
  "Files need the session when attach paths come from its functions.
Every note with an id gets its attach dir through
`org-attach-id-to-path-function-list'; a function the worker does
not have would fail every file there, only to be parsed again in the
session.  Org's own functions are fine."
  (let ((vulpea-db--extractors nil)
        (vulpea-db-index-heading-level t)
        (vulpea-db-worker--broken nil))
    (let ((org-attach-id-to-path-function-list
           (default-value 'org-attach-id-to-path-function-list)))
      (should-not (vulpea-db-worker-rejection-reasons "x.org")))
    (let ((org-attach-id-to-path-function-list
           '(vulpea-db-worker-test--attach-path
             org-attach-id-uuid-folder-format)))
      (should (memq 'attach-path-functions
                    (vulpea-db-worker-rejection-reasons "x.org"))))
    (let ((org-attach-id-to-path-function-list
           (list (lambda (id) id))))
      (should (memq 'attach-path-functions
                    (vulpea-db-worker-rejection-reasons "x.org"))))))

(ert-deftest vulpea-db-worker-recognizes-org-attach-functions-from-source ()
  "Org's own attach functions are recognized however org was loaded.
From compressed source the file is org-attach.el.gz, whose base name
is not \"org-attach\"; comparing base names would reject everyone."
  (let ((org-file "/opt/org/org-attach.el.gz"))
    (cl-letf* ((orig (symbol-function 'symbol-file))
               ((symbol-function 'symbol-file)
                (lambda (sym &optional type native)
                  (cond
                   ((eq sym 'vulpea-db-worker-test--attach-path) "/home/me/init.el")
                   ((string-prefix-p "org-attach" (symbol-name sym)) org-file)
                   (t (funcall orig sym type native))))))
      (should (vulpea-db-worker--org-attach-function-p
               'org-attach-id-uuid-folder-format))
      (should-not (vulpea-db-worker--org-attach-function-p
                   'vulpea-db-worker-test--attach-path)))))

(ert-deftest vulpea-db-worker-attach-decision-computed-once ()
  "The attach path check does not walk `load-history' per file.
The sync queue asks about every file it dispatches; the answer only
changes with the function list or with what is loaded."
  (let ((vulpea-db--extractors nil)
        (vulpea-db-index-heading-level t)
        (vulpea-db-worker--broken nil)
        (org-attach-id-to-path-function-list
         (copy-sequence (default-value 'org-attach-id-to-path-function-list)))
        (calls 0))
    (cl-letf* ((orig (symbol-function 'symbol-file))
               ((symbol-function 'symbol-file)
                (lambda (&rest args)
                  (setq calls (1+ calls))
                  (apply orig args))))
      (dotimes (_ 100)
        (should-not (vulpea-db-worker-rejection-reasons "x.org"))))
    (should (<= calls (* 2 (length org-attach-id-to-path-function-list))))))

(ert-deftest vulpea-db-worker-attach-decision-follows-changes ()
  "The attach path decision flips with the setting and with loads.
Setting the list, editing it in place and loading a file that
redefines a function in it must all be seen by the next check."
  (let ((vulpea-db--extractors nil)
        (vulpea-db-index-heading-level t)
        (vulpea-db-worker--broken nil)
        (org-attach-id-to-path-function-list
         (copy-sequence (default-value 'org-attach-id-to-path-function-list))))
    (should-not (vulpea-db-worker-rejection-reasons "x.org"))
    ;; Set to a list holding a session function
    (setq org-attach-id-to-path-function-list
          (cons 'vulpea-db-worker-test--attach-path
                org-attach-id-to-path-function-list))
    (should (equal '(attach-path-functions)
                   (vulpea-db-worker-rejection-reasons "x.org")))
    ;; Edited in place back to org's own functions
    (setcar org-attach-id-to-path-function-list
            'org-attach-id-uuid-folder-format)
    (should-not (vulpea-db-worker-rejection-reasons "x.org"))
    ;; Same list, but a load redefined one of its functions elsewhere
    (let ((foreign nil))
      (cl-letf* ((orig (symbol-function 'symbol-file))
                 ((symbol-function 'symbol-file)
                  (lambda (sym &optional type native)
                    (if (and foreign (eq sym 'org-attach-id-uuid-folder-format))
                        "/home/me/init.el"
                      (funcall orig sym type native)))))
        (should-not (vulpea-db-worker-rejection-reasons "x.org"))
        (setq foreign t)
        (let ((load-history (cons (list "/home/me/init.el") load-history)))
          (should (equal '(attach-path-functions)
                         (vulpea-db-worker-rejection-reasons "x.org"))))))))

(ert-deftest vulpea-db-worker-sends-attach-dir-over-nil-placeholder ()
  "A nil placeholder for `org-attach-id-dir' does not reach the worker.
Doom Emacs binds the variable to nil before org-attach is loaded and
fills it in once it is; the worker needs the filled in value.  See
issue #498."
  (let* ((emacs (expand-file-name invocation-name invocation-directory))
         (output
          (with-temp-buffer
            (apply #'call-process emacs nil t nil
                   (append
                    (list "--batch" "-Q")
                    (mapcan (lambda (dir) (list "-L" dir))
                            (seq-filter #'stringp load-path))
                    (list "--eval"
                          (prin1-to-string
                           '(progn
                              (defvar org-attach-id-dir nil)
                              (with-eval-after-load 'org-attach
                                (unless org-attach-id-dir
                                  (setq-default org-attach-id-dir ".attach/")))
                              (require 'vulpea-db-worker)
                              (princ (format "ATTACH=%S"
                                             (alist-get
                                              'org-attach-id-dir
                                              (nth 1 (vulpea-db-worker--settings-form))))))))))
            (buffer-string))))
    (should (string-match-p "ATTACH=\"\\.attach/\"" output))))

;;; Settings classification

(defun vulpea-db-worker-test--worker-sources ()
  "Return the source files of every vulpea feature the worker loads.
Follows `require' forms from vulpea-db-worker.el, so a module the
worker starts loading is scanned without updating this test."
  (let ((queue (list 'vulpea-db-worker))
        seen files)
    (while queue
      (let ((feature (pop queue)))
        (unless (memq feature seen)
          (push feature seen)
          (let ((file (locate-library (format "%s.el" feature) t)))
            (push file files)
            (with-temp-buffer
              (insert-file-contents file)
              (goto-char (point-min))
              (condition-case nil
                  (while t
                    (pcase (read (current-buffer))
                      (`(require ',(and dep (pred symbolp)) . ,_)
                       (when (string-prefix-p "vulpea" (symbol-name dep))
                         (push dep queue)))))
                (end-of-file nil)))))))
    files))

(defun vulpea-db-worker-test--referenced-customs (files)
  "Return the customizable variables whose symbols appear in FILES.
The two classification lists are skipped: naming a setting there must
not count as the worker's code reading it, or dropping a setting from
the allowlist would also drop it from the candidates."
  (let ((found (make-hash-table :test #'eq)))
    (cl-labels ((walk (form)
                  (cond
                   ((symbolp form)
                    (when (custom-variable-p form)
                      (puthash form t found)))
                   ((consp form)
                    (walk (car form))
                    (walk (cdr form)))
                   ((vectorp form)
                    (mapc #'walk form)))))
      (dolist (file files)
        (with-temp-buffer
          (insert-file-contents file)
          (goto-char (point-min))
          (condition-case nil
              (while t
                (let ((form (read (current-buffer))))
                  (unless (and (eq (car-safe form) 'defconst)
                               (memq (cadr form)
                                     '(vulpea-db-worker--settings-vars
                                       vulpea-db-worker--settings-not-mirrored)))
                    (walk form))))
            (end-of-file nil)))))
    (hash-table-keys found)))

(defconst vulpea-db-worker-test--org-internal-settings
  '(org-archive-tag
    org-use-tag-inheritance
    org-tags-exclude-from-inheritance
    org-use-property-inheritance
    org-category
    org-inlinetask-min-level
    enable-local-variables
    enable-dir-local-variables
    safe-local-variable-values
    ignored-local-variables
    ignored-local-variable-values
    safe-local-variable-directories
    enable-local-eval
    org-attach-id-dir
    org-attach-id-to-path-function-list
    org-attach-use-inheritance
    org-link-abbrev-alist
    org-todo-keywords
    org-plain-list-ordered-item-terminator
    org-list-allow-alphabetical)
  "Settings extraction reads inside org and Emacs internals.
The classification test only sees what vulpea's code names, so these
are pinned by hand: dropping one from the allowlist must fail.")

(ert-deftest vulpea-db-worker-mirrors-org-internal-settings ()
  "Settings read inside org's own functions stay on the allowlist."
  (should (equal (seq-remove (lambda (sym)
                               (memq sym vulpea-db-worker--settings-vars))
                             vulpea-db-worker-test--org-internal-settings)
                 nil)))

(ert-deftest vulpea-db-worker-settings-are-classified ()
  "Every setting extraction may read is either mirrored or excused.
The worker is a clean `emacs --batch' process: a setting missing from
`vulpea-db-worker--settings-vars' keeps its default there, so users
who customize it get different results from the worker than from
their session, and the async-vs-sync equivalence tests, which run
with defaults, cannot notice.  Candidates are all vulpea-db- and
vulpea-buffer- options plus every option the worker's code names.  A
failure lists the unclassified ones: add each to the allowlist, or
to `vulpea-db-worker--settings-not-mirrored' with the reason."
  ;; The worker loads org-attach on demand; load it here so its
  ;; options are custom variables the scan can see
  (require 'org-attach)
  (let* ((prefixed nil)
         (_ (mapatoms
             (lambda (sym)
               (when (and (custom-variable-p sym)
                          (string-match-p "\\`vulpea-\\(?:db\\|buffer\\)-"
                                          (symbol-name sym)))
                 (push sym prefixed)))))
         (candidates (seq-uniq
                      (append prefixed
                              (vulpea-db-worker-test--referenced-customs
                               (vulpea-db-worker-test--worker-sources)))))
         (unclassified
          (sort (seq-remove
                 (lambda (sym)
                   (or (memq sym vulpea-db-worker--settings-vars)
                       (assq sym vulpea-db-worker--settings-not-mirrored)))
                 candidates)
                (lambda (a b) (string< a b)))))
    (should (equal unclassified nil))))

(ert-deftest vulpea-db-worker-settings-classification-consistent ()
  "No setting is both mirrored and excused, and every excuse has a reason."
  (dolist (entry vulpea-db-worker--settings-not-mirrored)
    (should (symbolp (car entry)))
    (should (stringp (cdr entry)))
    (should-not (memq (car entry) vulpea-db-worker--settings-vars))))

(ert-deftest vulpea-db-worker-command-prefers-newer ()
  "The worker command forces `load-prefer-newer'.

The worker is spawned with -Q, so without this it silently loads a
stale .elc even when the .el next to it is newer - and then runs
different extraction code than the main process (which, under eldev,
prefers the newer source).  The mismatch is invisible until an
extractor observes behavior the stale bytecode predates."
  (let ((cmd (vulpea-db-worker--command)))
    (should (member "(setq load-prefer-newer t)" cmd))
    ;; It must take effect before the worker library itself is loaded.
    (should (< (seq-position cmd "(setq load-prefer-newer t)")
               (seq-position cmd "-l")))))

(defmacro vulpea-db-worker-test--with-stale-org (&rest body)
  "Run BODY with a stale Org copy shadowing the loaded one on `load-path'.
The copy's libraries signal when loaded, so any process that picks
them up instead of the Org the session runs fails loudly."
  (declare (indent 0))
  `(let ((stale (make-temp-file "vulpea-stale-org-" t)))
     (unwind-protect
         (progn
           (dolist (lib '("org" "org-element" "org-attach" "org-id"))
             (with-temp-file (expand-file-name (concat lib ".el") stale)
               (insert (format "(error \"Stale %s loaded\")\n" lib))))
           (let ((load-path (cons stale load-path)))
             ,@body))
       (delete-directory stale t))))

(ert-deftest vulpea-db-worker-command-pins-session-org ()
  "The worker loads Org from where the session loaded it.

With a mixed Org install (an old Org ahead of the bundled one on
`load-path', but the bundled one loaded early), the worker would
otherwise resolve Org from `load-path' afresh and run vulpea code
compiled against one Org on top of another (#550)."
  (vulpea-db-worker-test--with-stale-org
    (let* ((cmd (vulpea-db-worker--command))
           (first-dir (nth (1+ (seq-position cmd "-L")) cmd)))
      (should (equal (file-truename (file-name-as-directory first-dir))
                     (file-truename
                      (file-name-directory
                       (symbol-file 'org-element 'provide))))))))

(ert-deftest vulpea-db-worker-ignores-shadowing-org ()
  "A stale Org ahead on `load-path' does not reach the worker (#550)."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: stale-org-note\n:END:\n#+title: Stale Org\n"
    (vulpea-db-worker-test--with-stale-org
      (let ((dumps (vulpea-db-worker-test--dumps path)))
        ;; A worker that dies on the stale Org still gets the file
        ;; indexed by the session's fallback, so the dumps alone
        ;; would match either way
        (should-not vulpea-db-worker--crash-times)
        (should (plist-get (cdr dumps) :notes))
        (should (equal (plist-get (car dumps) :notes)
                       (plist-get (cdr dumps) :notes)))))))

(ert-deftest vulpea-db-worker-async-database-equals-sync ()
  "Worker-extracted data lands in the database byte-identically.
Indexes the adversarial corpus twice - synchronously in one database,
through the worker in another - and requires every table to match.
This is the correctness contract of async extraction."
  (vulpea-db-worker-test--with-file
      vulpea-db-extract-test--granularity-corpus
    (let ((vulpea-db-index-heading-level t)
          sync-dump async-dump)
      ;; Sync reference
      (vulpea-test--with-temp-db
        (vulpea-db)
        (vulpea-db-update-file path)
        (setq sync-dump (vulpea-db-worker-test--db-dump)))
      ;; Async via worker
      (vulpea-test--with-temp-db
        (vulpea-db)
        (should (vulpea-db-worker-can-handle-p path))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (setq async-dump (vulpea-db-worker-test--db-dump)))
      (should (equal (plist-get sync-dump :files)
                     (plist-get async-dump :files)))
      (dolist (table '(:notes :tags :links :meta :properties))
        (should (equal (plist-get sync-dump table)
                       (plist-get async-dump table)))))))

(defun vulpea-db-worker-test--dumps (path)
  "Index PATH synchronously and through the worker; return both dumps.
Returns (SYNC . ASYNC), each from its own temporary database."
  (let (sync-dump async-dump)
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      (setq sync-dump (vulpea-db-worker-test--db-dump)))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait)
          (setq async-dump (vulpea-db-worker-test--db-dump)))
      (vulpea-db-worker-stop))
    (cons sync-dump async-dump)))

(ert-deftest vulpea-db-worker-honors-approved-dir-locals ()
  "An unsafe dir-local the user approved reaches the worker too.
Approving one stores it in `safe-local-variable-values'; the worker
must see that list, or it silently drops the value."
  (let* ((dir (make-temp-file "vulpea-worker-approved-" t))
         (path (expand-file-name "note.org" dir))
         (vulpea-db-parse-method 'temp-buffer)
         (enable-local-variables t)
         (org-use-tag-inheritance t)
         (safe-local-variable-values '((org-use-tag-inheritance))))
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" dir)
            (prin1 '((org-mode . ((org-use-tag-inheritance . nil))))
                   (current-buffer)))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: approved-file\n:END:\n"
                    "#+title: F\n#+filetags: :ftag:\n\n"
                    "* H\n:PROPERTIES:\n:ID: approved-h\n:END:\n"))
          (let* ((dumps (vulpea-db-worker-test--dumps path))
                 (sync-tags (plist-get (car dumps) :tags)))
            (should-not (assoc "approved-h" sync-tags))
            (should (equal sync-tags (plist-get (cdr dumps) :tags)))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-applies-safe-dir-locals-despite-unknown-ones ()
  "A dir-local only the session knows is safe does not cost the rest.
Packages mark their variables safe with a `safe-local-variable'
property, and the worker does not load them.  With
`enable-local-variables' t one unknown variable sends the whole set
to a prompt, which a batch process answers with no; the worker must
still apply the variables it does know are safe, like the category."
  (let* ((dir (make-temp-file "vulpea-worker-unknown-" t))
         (path (expand-file-name "note.org" dir))
         (vulpea-db-parse-method 'temp-buffer)
         (enable-local-variables t))
    (put 'vulpea-db-worker-test--package-var 'safe-local-variable #'stringp)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" dir)
            (prin1 '((org-mode . ((org-category . "dirlocal")
                                  (vulpea-db-worker-test--package-var . "x"))))
                   (current-buffer)))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: unknown-file\n:END:\n#+title: F\n"))
          (let ((dumps (vulpea-db-worker-test--dumps path)))
            (should (equal (nth 14 (assoc "unknown-file"
                                          (plist-get (car dumps) :notes)))
                           "dirlocal"))
            (should (equal (plist-get (car dumps) :notes)
                           (plist-get (cdr dumps) :notes)))))
      (put 'vulpea-db-worker-test--package-var 'safe-local-variable nil)
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-honors-settings-marked-safe-in-session ()
  "A setting the user marked safe applies from dir-locals in the worker.
Marking an org option safe with a `safe-local-variable' property in
the init file is how a dir-local for it applies without a prompt;
the worker never read that init file."
  (let* ((dir (make-temp-file "vulpea-worker-marked-safe-" t))
         (path (expand-file-name "note.org" dir))
         (vulpea-db-parse-method 'temp-buffer)
         (enable-local-variables t)
         (org-use-tag-inheritance t)
         (old-prop (get 'org-use-tag-inheritance 'safe-local-variable)))
    (put 'org-use-tag-inheritance 'safe-local-variable #'booleanp)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" dir)
            (prin1 '((org-mode . ((org-use-tag-inheritance . nil))))
                   (current-buffer)))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: marked-file\n:END:\n"
                    "#+title: F\n#+filetags: :ftag:\n\n"
                    "* H\n:PROPERTIES:\n:ID: marked-h\n:END:\n"))
          (let* ((dumps (vulpea-db-worker-test--dumps path))
                 (sync-tags (plist-get (car dumps) :tags)))
            (should-not (assoc "marked-h" sync-tags))
            (should (equal sync-tags (plist-get (cdr dumps) :tags)))))
      (put 'org-use-tag-inheritance 'safe-local-variable old-prop)
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-honors-link-abbreviations ()
  "Links written with an `org-link-abbrev-alist' abbreviation match.
Org expands abbreviations while parsing, so a worker without them
indexes such a link as a fuzzy one and the backlink disappears."
  (let ((org-link-abbrev-alist '(("nt" . "id:%s"))))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: abbrev-src\n:END:\n#+title: S\n\n[[nt:abbrev-target]]\n"
      (let ((dumps (vulpea-db-worker-test--dumps path)))
        (should (equal (mapcar (lambda (row) (list (nth 1 row) (nth 2 row)))
                               (plist-get (car dumps) :links))
                       '(("abbrev-target" "id"))))
        (should (equal (plist-get (car dumps) :links)
                       (plist-get (cdr dumps) :links)))))))

(defun vulpea-db-worker-test--abbrev-fn (tag)
  "Expand link abbreviation TAG, as a session-only function would."
  (concat "id:" tag))

(ert-deftest vulpea-db-worker-sends-only-portable-link-abbreviations ()
  "Function-valued abbreviations are named, not sent, to the worker.
The function exists only in the session; depending on the org
version, the worker would either fail or silently index the link as
a fuzzy one."
  (let* ((org-link-abbrev-alist '(("str" . "https://example.com/%s")
                                  ("fn" . vulpea-db-worker-test--abbrev-fn)
                                  ("pct" . "https://example.com/%(upcase)")))
         (sent (alist-get 'org-link-abbrev-alist
                          (nth 1 (vulpea-db-worker--settings-form)))))
    (should (equal sent '(("str" . "https://example.com/%s")
                          ("fn" . :vulpea-session-function)
                          ("pct" . :vulpea-session-function))))))

(ert-deftest vulpea-db-worker-hands-back-files-using-session-abbreviations ()
  "The worker refuses a file that uses a session-only abbreviation.
It answers with an error, which the main process turns into a
synchronous index; files that do not use it are extracted as usual."
  (let ((org-link-abbrev-alist '(("str" . "https://example.com/%s")))
        (vulpea-db-worker--session-abbrev-tags nil))
    (setq org-link-abbrev-alist '(("str" . "https://example.com/%s")
                                  ("fn" . :vulpea-session-function)))
    (vulpea-db-worker--apply-session-abbrevs)
    (should (equal org-link-abbrev-alist '(("str" . "https://example.com/%s"))))
    (should (equal vulpea-db-worker--session-abbrev-tags '("fn")))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: uses-fn\n:END:\n#+title: U\n\n[[fn:target]]\n"
      (should (vulpea-db-worker--session-abbrev-used-p path)))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: no-fn\n:END:\n#+title: N\n\n[[str:target]] and fn:plain\n"
      (should-not (vulpea-db-worker--session-abbrev-used-p path)))))

(defun vulpea-db-worker-test--pct-fn (tag)
  "Expand TAG for a %(...) link abbreviation."
  (concat "id:" tag))
(put 'vulpea-db-worker-test--pct-fn 'org-link-abbrev-safe t)

(ert-deftest vulpea-db-worker-percent-function-abbreviations ()
  "A %(fn) link abbreviation indexes the same through the worker."
  (let ((org-link-abbrev-alist
         '(("pf" . "%(vulpea-db-worker-test--pct-fn)"))))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: pct-src\n:END:\n#+title: S\n\n[[pf:pct-target]]\n"
      (let ((dumps (let ((inhibit-message t))
                     (vulpea-db-worker-test--dumps path))))
        (should (equal (mapcar (lambda (row) (list (nth 1 row) (nth 2 row)))
                               (plist-get (car dumps) :links))
                       '(("pct-target" "id"))))
        (should (equal (plist-get (car dumps) :links)
                       (plist-get (cdr dumps) :links)))))))

(ert-deftest vulpea-db-worker-percent-function-link-keywords ()
  "A file whose own #+LINK: calls a function indexes the same.
The worker parses it, finds the keyword needs a session function and
hands the file back; a file with a plain #+LINK: stays in the worker."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: kw-src\n:END:\n#+title: K\n#+LINK: pk %(vulpea-db-worker-test--pct-fn)\n\n[[pk:kw-target]]\n"
    (let ((dumps (let ((inhibit-message t))
                   (vulpea-db-worker-test--dumps path))))
      (should (equal (mapcar (lambda (row) (list (nth 1 row) (nth 2 row)))
                             (plist-get (car dumps) :links))
                     '(("kw-target" "id"))))
      (should (equal (plist-get (car dumps) :links)
                     (plist-get (cdr dumps) :links)))))
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: kw-plain\n:END:\n#+title: K\n#+LINK: pk https://example.com/%s\n\n[[pk:x]]\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let (statuses)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_p status _c) (push status statuses)))))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait))
        (should (equal statuses '(applied)))))))

(defun vulpea-db-worker-test--handbacks-of (path)
  "Request PATH from the worker; return how often it was handed back.
A handed-back file is indexed by the fallback and completes as
applied too, so the fallback queue is where the difference shows."
  (let ((handbacks 0)
        (queue (symbol-function 'vulpea-db-worker--queue-fallback)))
    (cl-letf (((symbol-function 'vulpea-db-worker--queue-fallback)
               (lambda (p)
                 (setq handbacks (1+ handbacks))
                 (funcall queue p))))
      (let ((inhibit-message t))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)))
    handbacks))

(ert-deftest vulpea-db-worker-percent-function-from-setupfile ()
  "A %(fn) abbreviation from a #+SETUPFILE: is handed back too.
Only org knows where an abbreviation came from, so the worker notes
the expansion itself rather than reading keywords."
  (let* ((dir (make-temp-file "vulpea-worker-setupfile-" t))
         (setup (expand-file-name "setup.org" dir))
         (path (expand-file-name "note.org" dir))
         (vulpea-db-parse-method 'temp-buffer))
    (unwind-protect
        (progn
          (with-temp-file setup
            (insert "#+LINK: sk %(vulpea-db-worker-test--pct-fn)\n"))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: setup-src\n:END:\n#+title: S\n"
                    "#+SETUPFILE: setup.org\n\n[[sk:setup-target]]\n"))
          (let ((dumps (let ((inhibit-message t))
                         (vulpea-db-worker-test--dumps path))))
            (should (equal (mapcar (lambda (row) (list (nth 1 row) (nth 2 row)))
                                   (plist-get (car dumps) :links))
                           '(("setup-target" "id"))))
            (should (equal (plist-get (car dumps) :links)
                           (plist-get (cdr dumps) :links)))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-keeps-files-that-expand-nothing ()
  "A %(fn) #+LINK: the parse never expands keeps the file in the worker.
Inside a source block it is not a keyword; with the
`single-temp-buffer' method no #+LINK: is read at all, in the
session either."
  (let ((vulpea-db-parse-method 'temp-buffer))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: in-src\n:END:\n#+title: B\n\n#+begin_src org\n#+LINK: sb %(vulpea-db-worker-test--pct-fn)\n[[sb:x]]\n#+end_src\n"
      (vulpea-test--with-temp-db
        (vulpea-db)
        (should (= 0 (vulpea-db-worker-test--handbacks-of path))))))
  (let ((vulpea-db-parse-method 'single-temp-buffer))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: stb-kw\n:END:\n#+title: K\n#+LINK: pk %(vulpea-db-worker-test--pct-fn)\n\n[[pk:kw-target]]\n"
      (vulpea-test--with-temp-db
        (vulpea-db)
        (should (= 0 (vulpea-db-worker-test--handbacks-of path))))
      (let ((dumps (vulpea-db-worker-test--dumps path)))
        (should (equal (plist-get (car dumps) :links)
                       (plist-get (cdr dumps) :links)))))))

(ert-deftest vulpea-db-worker-link-abbreviation-functions ()
  "A function-valued link abbreviation is expanded by the session.
The function exists only in the session, so the worker hands files
that use it back to the main process; files that do not use it are
still extracted in the worker."
  (let ((org-link-abbrev-alist
         '(("fn" . vulpea-db-worker-test--abbrev-fn))))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: abbrev-fn-src\n:END:\n#+title: S\n\n[[fn:abbrev-fn-target]]\n"
      (let ((dumps (let ((inhibit-message t))
                     (vulpea-db-worker-test--dumps path))))
        (should (equal (mapcar (lambda (row) (list (nth 1 row) (nth 2 row)))
                               (plist-get (car dumps) :links))
                       '(("abbrev-fn-target" "id"))))
        (should (equal (plist-get (car dumps) :links)
                       (plist-get (cdr dumps) :links)))))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: abbrev-fn-plain\n:END:\n#+title: P\n"
      (vulpea-test--with-temp-db
        (vulpea-db)
        (let (statuses)
          (let ((vulpea-db-worker-done-functions
                 (list (lambda (_p status _c) (push status statuses)))))
            (vulpea-db-worker-request path)
            (vulpea-db-worker-test--wait))
          (should (equal statuses '(applied))))))))

(ert-deftest vulpea-db-worker-honors-file-keywords-and-dir-locals ()
  "In-file keywords and dir-locals reach the worker as they reach the session.
The worker skips the user's mode hooks but re-runs `org-mode' per
file under the default parse method, which reads #+TODO and applies
dir-locals; the doctor points people with hook-set settings there."
  (let* ((dir (make-temp-file "vulpea-worker-dirlocals-" t))
         (path (expand-file-name "note.org" dir))
         (vulpea-db-parse-method 'temp-buffer)
         (enable-local-variables :all)
         sync-dump async-dump)
    (unwind-protect
        (progn
          (with-temp-file (expand-file-name ".dir-locals.el" dir)
            (prin1 '((org-mode . ((org-category . "dirlocal"))))
                   (current-buffer)))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: dirlocal-file\n:END:\n#+title: F\n"
                    "#+TODO: TODO WAITING | DONE\n\n"
                    "* WAITING Call Bob\n:PROPERTIES:\n:ID: dirlocal-h\n:END:\n"))
          (vulpea-test--with-temp-db
            (vulpea-db)
            (vulpea-db-update-file path)
            (setq sync-dump (vulpea-db-worker-test--db-dump)))
          (vulpea-test--with-temp-db
            (vulpea-db)
            (vulpea-db-worker-request path)
            (vulpea-db-worker-test--wait)
            (setq async-dump (vulpea-db-worker-test--db-dump)))
          (let ((heading (assoc "dirlocal-h" (plist-get sync-dump :notes))))
            (should (equal (nth 3 heading) "Call Bob"))
            (should (equal (nth 9 heading) "WAITING"))
            (should (equal (nth 14 heading) "dirlocal")))
          (should (equal (plist-get sync-dump :notes)
                         (plist-get async-dump :notes))))
      (vulpea-db-worker-stop)
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-async-database-equals-sync-headings-off ()
  "The worker agrees with sync indexing when heading notes are off.
Heading content then belongs to the file note, so the links table is
where a mismatch in the mirrored setting would show."
  (vulpea-db-worker-test--with-file
      vulpea-db-extract-test--granularity-corpus
    (let ((vulpea-db-index-heading-level nil)
          sync-dump async-dump)
      (vulpea-test--with-temp-db
        (vulpea-db)
        (vulpea-db-update-file path)
        (setq sync-dump (vulpea-db-worker-test--db-dump)))
      (vulpea-test--with-temp-db
        (vulpea-db)
        (should (vulpea-db-worker-can-handle-p path))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (setq async-dump (vulpea-db-worker-test--db-dump)))
      (should (member "h-body-target"
                      (mapcar #'cadr (plist-get sync-dump :links))))
      (dolist (table '(:notes :tags :links :meta :properties))
        (should (equal (plist-get sync-dump table)
                       (plist-get async-dump table)))))))

(ert-deftest vulpea-db-worker-async-database-equals-sync-inline-tasks ()
  "The worker recognizes inline tasks at the session's custom level."
  (require 'org-inlinetask)
  (vulpea-db-worker-test--with-file
      (concat ":PROPERTIES:\n:ID: inline-file\n:END:\n#+TITLE: Inline tasks\n"
              "* Parent\n"
              "*** TODO Inline task\n:PROPERTIES:\n:ID: inline-task\n:END:\n"
              "Task body.\n*** END\n"
              "** Ordinary note\n:PROPERTIES:\n:ID: ordinary-note\n:END:\n")
    (let ((vulpea-db-index-heading-level t)
          (vulpea-db-async-extraction t)
          (org-inlinetask-min-level 3))
      (vulpea-test--with-temp-db
        (vulpea-db)
        (vulpea-db-update-file path)
        (should-not (vulpea-db-get-by-id "inline-task"))
        (should (vulpea-db-get-by-id "ordinary-note"))
        (let ((sync-dump (vulpea-db-worker-test--db-dump)))
          (vulpea-db-worker-request path t)
          (vulpea-db-worker-test--wait)
          (should (equal (vulpea-db-worker-test--db-dump) sync-dump)))
        ;; With the same worker still running, raising the cutoff
        ;; makes the level-three task a heading note.
        (setq org-inlinetask-min-level 4)
        (vulpea-db-worker-refresh-if-changed)
        (vulpea-db-worker-request path t)
        (vulpea-db-worker-test--wait)
        (should (vulpea-db-get-by-id "inline-task"))))))

(ert-deftest vulpea-db-worker-unchanged-content-refreshes-stamp ()
  "Touching a file without changing content only refreshes the stamp.
The worker reports the same content hash; no notes are rewritten and
the done hook reports `unchanged'."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: stamp-id\n:END:\n#+TITLE: Stamp\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      (set-file-times path (time-add (current-time) 10))
      (let (statuses)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_path status _count)
                       (push status statuses)))))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait))
        (should (equal statuses '(unchanged)))
        ;; Stored mtime caught up with the touch
        (let ((stored (vulpea-db--get-file-hash path))
              (attrs (file-attributes path)))
          (should (equal (plist-get stored :mtime)
                         (float-time
                          (file-attribute-modification-time attrs)))))))))

(ert-deftest vulpea-db-worker-updated-hook-fires-on-worker-apply ()
  "`vulpea-db-updated-functions' announces a worker-indexed file.
Regardless of write mode - streamed apply in the main process, or a
full-write reply - one file indexed through the worker produces one
data-changed announcement with the path and note count."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: updated-hook-worker\n:END:\n#+TITLE: U\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let (calls)
        (let ((vulpea-db-updated-functions
               (list (lambda (p count) (push (list p count) calls)))))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait))
        (should (equal calls (list (list path 1))))))))

(ert-deftest vulpea-db-worker-updated-hook-fires-on-written-reply ()
  "A full-write `written' reply announces the data change.
In full-write mode `vulpea-db--apply-parse-ctx' runs inside the
worker process, out of reach of main-process listeners; the main
process must run `vulpea-db-updated-functions' when the reply lands."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: written-hook-note\n:END:\n#+TITLE: W\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let* ((attrs (file-attributes path))
             (mtime (float-time (file-attribute-modification-time attrs)))
             (size (file-attribute-size attrs))
             calls statuses)
        (let ((vulpea-db-updated-functions
               (list (lambda (p count) (push (list p count) calls))))
              (vulpea-db-worker-done-functions
               (list (lambda (_p status _c) (push status statuses)))))
          (vulpea-db-worker--dispatch
           (list 'written path "somehash" mtime size 1
                 (list "written-hook-note") nil)))
        (should (equal statuses '(applied)))
        (should (equal calls (list (list path 1))))))))

(ert-deftest vulpea-db-worker-updated-hook-fires-on-written-missing ()
  "Ghost-row cleanup on a written reply announces the removal.
A written reply for a vanished file removes what the worker
committed; that is a data change and must reach
`vulpea-db-updated-functions' as (PATH 0)."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path "/tmp/vulpea-ghost-hook-test.org")
          calls statuses)
      (vulpea-db--insert-note
       :id "ghost-hook-id" :path path :level 0 :pos 0 :title "Ghost"
       :properties nil :modified-at "2026-07-06 10:00:00")
      (vulpea-db--update-file-hash path "somehash" 1.0 10)
      (let ((vulpea-db-updated-functions
             (list (lambda (p count) (push (list p count) calls))))
            (vulpea-db-worker-done-functions
             (list (lambda (_p status _c) (push status statuses)))))
        (vulpea-db-worker--dispatch
         (list 'written path "somehash" 1.0 10 1 (list "ghost-hook-id") nil)))
      (should (equal statuses '(missing)))
      (should (equal calls (list (list path 0)))))))

(ert-deftest vulpea-db-worker-updated-hook-silent-on-unchanged ()
  "An unchanged-content completion announces no data change.
Only the stored stamp is refreshed; `vulpea-db-updated-functions'
stays silent while `vulpea-db-worker-done-functions' reports
`unchanged'."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: updated-hook-unchanged\n:END:\n#+TITLE: S\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      (set-file-times path (time-add (current-time) 10))
      (let (calls statuses)
        (let ((vulpea-db-updated-functions
               (list (lambda (p count) (push (list p count) calls))))
              (vulpea-db-worker-done-functions
               (list (lambda (_p status _c) (push status statuses)))))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait))
        (should (equal statuses '(unchanged)))
        (should-not calls)))))

(ert-deftest vulpea-db-worker-stale-result-discarded-and-requeued ()
  "A file that changes mid-parse is not applied from the stale result.
Simulated by rewriting the file after `done' data is fabricated: the
completion handler must report `stale' and leave the database alone."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: stale-id\n:END:\n#+TITLE: Old\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let* ((attrs (file-attributes path))
             (old-mtime (float-time (file-attribute-modification-time attrs)))
             (old-size (file-attribute-size attrs))
             statuses)
        ;; Change the file so the recorded stamp no longer matches
        (with-temp-buffer
          (insert ":PROPERTIES:\n:ID: stale-id\n:END:\n#+TITLE: Newer and longer\n")
          (write-region (point-min) (point-max) path nil 'silent))
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_path status _count)
                       (push status statuses)))))
          ;; Complete with the outdated stamp, as a slow worker would
          (vulpea-db-worker--complete
           path "some-hash" old-mtime old-size
           (list :path path :file-node (list :id "stale-id" :title "Old"))))
        (should (equal statuses '(stale)))
        (should (= 0 (caar (emacsql (vulpea-db)
                                    [:select (funcall count *)
                                     :from notes :where (= id $s1)]
                                    "stale-id"))))))))

(ert-deftest vulpea-db-worker-restarts-after-crash ()
  "Killing the worker mid-session does not lose the ability to index."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: crash-id\n:END:\n#+TITLE: Crash\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      ;; Spawn and let it settle, then kill it
      (vulpea-db-worker--ensure)
      (let ((proc vulpea-db-worker--process))
        (delete-process proc)
        (while (process-live-p proc)
          (accept-process-output nil 0.05)))
      ;; A new request must transparently spawn a fresh worker
      (vulpea-db-worker-request path)
      (vulpea-db-worker-test--wait)
      (should (= 1 (caar (emacsql (vulpea-db)
                                  [:select (funcall count *)
                                   :from notes :where (= id $s1)]
                                  "crash-id")))))))

(ert-deftest vulpea-db-worker-respects-settings ()
  "The worker mirrors allowlisted settings from the main process.
With `vulpea-db-index-plain-links' nil, plain links must be absent
from worker-extracted results too."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: settings-id\n:END:\n#+TITLE: S\n\nSee [[id:bracket-target][b]] and https://plain.example.com here.\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-index-plain-links nil))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait))
      (let ((dests (mapcar #'car
                           (emacsql (vulpea-db)
                                    [:select [dest] :from links
                                     :where (= source $s1)]
                                    "settings-id"))))
        (should (member "bracket-target" dests))
        (should-not (member "//plain.example.com" dests))))))

(ert-deftest vulpea-db-worker-mirrors-org-category ()
  "The worker mirrors the default value of `org-category'.

Extraction reads `org-category' from the parse buffer, which for
temp-buffer methods resolves to the default value; the worker must
see the same default the main process has.
https://github.com/d12frosted/vulpea/issues/389"
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: org-cat-id\n:END:\n#+TITLE: C\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((org-category "mirrored-cat"))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait))
      (should (equal "mirrored-cat"
                     (caar (emacsql (vulpea-db)
                                    [:select [category] :from notes
                                     :where (= id $s1)]
                                    "org-cat-id")))))))

(ert-deftest vulpea-db-worker-can-handle-p-rejections ()
  "The worker refuses work it cannot replicate faithfully."
  (should (vulpea-db-worker-can-handle-p "/tmp/note.org"))
  ;; Encrypted files need interactive decryption
  (should-not (vulpea-db-worker-can-handle-p "/tmp/note.org.gpg"))
  ;; AST-reading extractor plugins never cross processes
  (let ((vulpea-db--extractors
         (list (make-vulpea-extractor :name 'fake :requires-ast t
                                      :extract-fn #'ignore))))
    (should-not (vulpea-db-worker-can-handle-p "/tmp/note.org")))
  ;; ...but only when declared: undeclared extractors run against a
  ;; nil-AST context in the main process, so the worker stays usable
  (let ((vulpea-db--extractors
         (list (make-vulpea-extractor :name 'fake :extract-fn #'ignore))))
    (should (vulpea-db-worker-can-handle-p "/tmp/note.org")))
  ;; Predicate-valued heading-level indexing is not serializable
  (let ((vulpea-db-index-heading-level (lambda (_) t)))
    (should-not (vulpea-db-worker-can-handle-p "/tmp/note.org"))))

(ert-deftest vulpea-db-worker-full-write-database-equals-sync ()
  "Full-write mode produces the same database as synchronous indexing.
The worker parses AND writes through its own connection (WAL); the
tables must match the synchronous reference byte for byte, and the
note IDs must still be registered with org-id in the main process."
  (vulpea-db-worker-test--with-file
      vulpea-db-extract-test--granularity-corpus
    (let ((vulpea-db-index-heading-level t)
          (org-id-track-globally t)
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil)
          sync-dump full-dump)
      (vulpea-test--with-temp-db
        (vulpea-db)
        (vulpea-db-update-file path)
        (setq sync-dump (vulpea-db-worker-test--db-dump)))
      (vulpea-test--with-temp-db
        (vulpea-db)
        (let ((vulpea-db-async-extraction 'full)
              (vulpea-db-note-index-filter-functions nil)
              statuses)
          (let ((vulpea-db-worker-done-functions
                 (list (lambda (_path status _count)
                         (push status statuses)))))
            (vulpea-db-worker-request path)
            (vulpea-db-worker-test--wait))
          (should (equal statuses '(applied)))
          ;; WAL is active on this database
          (should (equal "wal"
                         (caar (sqlite-select
                                (oref (vulpea-db) handle)
                                "PRAGMA journal_mode"))))
          (setq full-dump (vulpea-db-worker-test--db-dump))
          ;; org-id registration happened in the main process
          (should (equal (gethash "corpus-file-id" org-id-locations)
                         (abbreviate-file-name path)))))
      (dolist (table '(:notes :tags :links :meta :properties :files))
        (should (equal (plist-get sync-dump table)
                       (plist-get full-dump table)))))))

(ert-deftest vulpea-db-worker-full-write-unregisters-released-ids ()
  "Full-write mode drops the org-id registration of an id a re-parse lost.
The worker's apply runs with SKIP-ORG-ID, so the released ids travel
in the `written' reply and are unregistered in the main process."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: fw-released-file\n:END:\n#+TITLE: F\n\n* H\n:PROPERTIES:\n:ID: fw-released-heading\n:END:\n"
    (let ((vulpea-db-index-heading-level t)
          (org-id-track-globally t)
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil))
      (vulpea-test--with-temp-db
        (vulpea-db)
        (let ((vulpea-db-async-extraction 'full)
              (vulpea-db-note-index-filter-functions nil)
              (afile (abbreviate-file-name path)))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait)
          (should (equal (gethash "fw-released-heading" org-id-locations) afile))
          (with-temp-file path
            (insert ":PROPERTIES:\n:ID: fw-released-file\n:END:\n#+TITLE: F\n"))
          (vulpea-db-worker-request path 'force)
          (vulpea-db-worker-test--wait)
          (should (equal (vulpea-db--get-file-note-ids path) '("fw-released-file")))
          (should-not (gethash "fw-released-heading" org-id-locations))
          (should (equal (gethash "fw-released-file" org-id-locations) afile)))))))

(ert-deftest vulpea-db-worker-full-write-honors-main-process-filters ()
  "Full-write degrades to extract-only while index filters exist.
`vulpea-db-note-index-filter-functions' run in the main process, so
with one registered the worker must not write directly - the filter
still decides what is indexed."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: kept-note\n:END:\n#+TITLE: Kept\n\n* Rejected\n:PROPERTIES:\n:ID: rejected-note\n:END:\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-index-heading-level t)
            (vulpea-db-async-extraction 'full)
            (vulpea-db-note-index-filter-functions
             (list (lambda (note)
                     (not (equal (vulpea-note-id note) "rejected-note"))))))
        (should-not (vulpea-db-worker--full-write-p))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (should (= 1 (caar (emacsql (vulpea-db)
                                    [:select (funcall count *)
                                     :from notes :where (= id $s1)]
                                    "kept-note"))))
        (should (= 0 (caar (emacsql (vulpea-db)
                                    [:select (funcall count *)
                                     :from notes :where (= id $s1)]
                                    "rejected-note"))))))))

(ert-deftest vulpea-db-worker-honors-exclude-children-property ()
  "The worker mirrors `vulpea-db-exclude-children-property'.
Subtree exclusion happens during extraction, so it has to work in the
worker too.  A non-default property name is used deliberately: the
default would be honored by the worker's own defaults even if the
setting were never sent across."
  (vulpea-db-worker-test--with-file
      (concat ":PROPERTIES:\n:ID: w-ic-file\n:END:\n#+TITLE: Area\n\n"
              "* Container\n"
              ":PROPERTIES:\n:ID: w-ic-container\n:NO_KIDS: t\n:END:\n\n"
              "** Child\n:PROPERTIES:\n:ID: w-ic-child\n:END:\n")
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-index-heading-level t)
            (vulpea-db-exclude-children-property "NO_KIDS")
            (vulpea-db-async-extraction 'full)
            (vulpea-db-note-index-filter-functions nil))
        (vulpea-db-worker-refresh-settings)
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (dolist (id '("w-ic-file" "w-ic-container"))
          (should (= 1 (caar (emacsql (vulpea-db)
                                      [:select (funcall count *)
                                       :from notes :where (= id $s1)]
                                      id)))))
        (should (= 0 (caar (emacsql (vulpea-db)
                                    [:select (funcall count *)
                                     :from notes :where (= id $s1)]
                                    "w-ic-child"))))))))

(ert-deftest vulpea-db-worker-honors-exclude-property-name-case ()
  "The worker matches `vulpea-db-exclude-property' case-insensitively.
Exclusion happens during extraction, so the worker has to normalize the
configured name the same way the main process does.  A lowercase
non-default name is used deliberately: it fails both when the setting
never crosses the process boundary and when it crosses unnormalized."
  (vulpea-db-worker-test--with-file
      (concat ":PROPERTIES:\n:ID: w-ic-kept\n:END:\n#+TITLE: Area\n\n"
              "* Excluded\n"
              ":PROPERTIES:\n:ID: w-ic-excluded\n:roam_exclude: t\n:END:\n")
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-index-heading-level t)
            (vulpea-db-exclude-property "roam_exclude")
            (vulpea-db-async-extraction 'full)
            (vulpea-db-note-index-filter-functions nil))
        (vulpea-db-worker-refresh-settings)
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (should (= 1 (caar (emacsql (vulpea-db)
                                    [:select (funcall count *)
                                     :from notes :where (= id $s1)]
                                    "w-ic-kept"))))
        (should (= 0 (caar (emacsql (vulpea-db)
                                    [:select (funcall count *)
                                     :from notes :where (= id $s1)]
                                    "w-ic-excluded"))))))))

(ert-deftest vulpea-db-worker-full-write-resolves-pending-claims ()
  "A refile with the destination written first heals through the worker.
End-to-end vulpea#469 in full-write mode: the worker's write of the
destination records the losing insert as a pending claim, its write
of the origin releases the id and carries the claimant in the reply,
and the main process re-requests the destination, which wins the id."
  (let ((origin (vulpea-test--create-temp-org-file
                 (concat ":PROPERTIES:\n:ID: fw-origin\n:END:\n"
                         "#+TITLE: Origin\n\n"
                         "* Task\n:PROPERTIES:\n:ID: fw-task\n:END:\n")))
        (dest (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: fw-dest\n:END:\n#+TITLE: Destination\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (let ((vulpea-db-index-heading-level t)
                (vulpea-db-async-extraction 'full)
                (vulpea-db-note-index-filter-functions nil))
            ;; The point of this test is the full-write leg; fail
            ;; loudly if the worker would degrade to streaming.
            (should (vulpea-db-worker--full-write-p))
            ;; Index both; the origin owns the task id.
            (vulpea-db-worker-request origin)
            (vulpea-db-worker-request dest)
            (vulpea-db-worker-test--wait)
            ;; Refile with the destination written and indexed first:
            ;; its insert loses to the origin's row, leaving a claim.
            (with-temp-file dest
              (insert ":PROPERTIES:\n:ID: fw-dest\n:END:\n"
                      "#+TITLE: Destination\n\n"
                      "* Task\n:PROPERTIES:\n:ID: fw-task\n:END:\n"))
            (vulpea-db-worker-request dest)
            (vulpea-db-worker-test--wait)
            (should (equal origin
                           (caar (emacsql (vulpea-db)
                                          [:select path :from notes
                                           :where (= id $s1)]
                                          "fw-task"))))
            (should (equal (list dest)
                           (vulpea-db--get-pending-claims "fw-task")))
            ;; The origin saved without the heading releases the id;
            ;; the destination is re-requested and wins it.
            (with-temp-file origin
              (insert ":PROPERTIES:\n:ID: fw-origin\n:END:\n"
                      "#+TITLE: Origin\n"))
            (vulpea-db-worker-request origin)
            (vulpea-db-worker-test--wait)
            (should (equal dest
                           (caar (emacsql (vulpea-db)
                                          [:select path :from notes
                                           :where (= id $s1)]
                                          "fw-task"))))
            (should-not (vulpea-db--get-pending-claims "fw-task"))))
      (vulpea-db-worker-stop)
      (dolist (file (list origin dest))
        (when (file-exists-p file)
          (delete-file file))))))

(ert-deftest vulpea-db-worker-full-write-unchanged-content-stamps ()
  "Full-write mode also short-circuits unchanged content."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: full-stamp-id\n:END:\n#+TITLE: Stamp\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      (set-file-times path (time-add (current-time) 10))
      (let ((vulpea-db-async-extraction 'full)
            statuses)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_path status _count)
                       (push status statuses)))))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait))
        (should (equal statuses '(unchanged)))))))

;;; Grouped writes in full-write mode

(defmacro vulpea-db-worker-test--with-notes (paths ids &rest body)
  "Run BODY with PATHS bound to temp notes, one per id in IDS.
Each note is a file-level note titled after its id.  The files and
the worker are cleaned up afterwards."
  (declare (indent 2))
  `(let ((,paths (mapcar (lambda (id)
                           (vulpea-test--create-temp-org-file
                            (format (concat ":PROPERTIES:\n:ID: %s\n:END:\n"
                                            "#+TITLE: %s\n")
                                    id id)))
                         ,ids))
         (vulpea-db-worker--broken nil)
         (vulpea-db-worker--crash-times nil))
     (unwind-protect
         (progn ,@body)
       (vulpea-db-worker-stop)
       (dolist (path ,paths)
         (when (file-exists-p path)
           (delete-file path))))))

(defmacro vulpea-db-worker-test--as-worker (&rest body)
  "Run BODY as the worker side, in this process, against a temp db.
Requests go through `vulpea-db-worker--handle-message' as the worker
loop would pass them.  REPLIES holds the reply forms in the order
they were sent; COMMITS counts the transactions committed.  Writes
are grouped, with a budget no test reaches.  SAVEPOINTS counts the
savepoints opened."
  (declare (indent 0))
  `(vulpea-test--with-temp-db
     (vulpea-db)
     (let ((vulpea-db-worker--db-location vulpea-db-location)
           (vulpea-db-worker--wal-connection nil)
           (vulpea-db-worker--wal-failed nil)
           (vulpea-db-worker--version-mismatch nil)
           (vulpea-db-worker--unresolved-extractors nil)
           (vulpea-db-worker--session-abbrev-tags nil)
           (vulpea-db-worker--pending nil)
           (vulpea-db-worker--pending-since nil)
           (vulpea-db-worker--grouped-writes t)
           (vulpea-db-worker--integer-mtimes t)
           (vulpea-db-worker--write-budget 600)
           (replies nil)
           (commits 0)
           (savepoints 0))
       (cl-letf* ((orig-execute (symbol-function 'sqlite-execute))
                  ((symbol-function 'vulpea-db-worker--reply)
                   (lambda (form)
                     (setq replies (append replies (list form)))))
                  ((symbol-function 'sqlite-execute)
                   (lambda (db statement &rest args)
                     (when (equal statement "COMMIT")
                       (setq commits (1+ commits)))
                     (when (string-prefix-p "SAVEPOINT" statement)
                       (setq savepoints (1+ savepoints)))
                     (apply orig-execute db statement args))))
         ,@body))))

(defun vulpea-db-worker-test--request (path)
  "Hand the worker side a parse-and-write request for PATH."
  (vulpea-db-worker--handle-message
   `(parse-and-write ,path ,vulpea-db-location nil)))

(ert-deftest vulpea-db-worker-grouped-writes-wait-for-flush ()
  "Grouped results are written together once the main process flushes.
Until the flush nothing is written or answered; then every result
lands in one transaction and is answered in request order."
  (vulpea-db-worker-test--with-notes paths '("group-a" "group-b" "group-c")
    (vulpea-db-worker-test--as-worker
      (mapc #'vulpea-db-worker-test--request paths)
      (should-not replies)
      (should (= commits 0))
      (should-not (vulpea-db-get-by-id "group-a"))
      (vulpea-db-worker--handle-message '(flush))
      (should (equal (mapcar #'car replies) '(written written written)))
      (should (equal (mapcar #'cadr replies) paths))
      (should (= commits 1))
      (should (equal (mapcar (lambda (id)
                               (vulpea-note-title (vulpea-db-get-by-id id)))
                             '("group-a" "group-b" "group-c"))
                     '("group-a" "group-b" "group-c")))
      ;; A flush with nothing pending is a no-op
      (vulpea-db-worker--handle-message '(flush))
      (should (= (length replies) 3))
      (should (= commits 1)))))

(ert-deftest vulpea-db-worker-ungrouped-writes-answer-at-once ()
  "Without grouped writes every request is written and answered alone.
A main process that never sends flush (one running older code) must
not leave results waiting."
  (vulpea-db-worker-test--with-notes paths '("alone-a" "alone-b")
    (vulpea-db-worker-test--as-worker
      (let ((vulpea-db-worker--grouped-writes nil))
        (vulpea-db-worker-test--request (car paths))
        (should (equal (mapcar #'car replies) '(written)))
        (should (= commits 1))
        (vulpea-db-worker-test--request (cadr paths))
        (should (equal (mapcar #'car replies) '(written written)))
        (should (= commits 2))))))

(ert-deftest vulpea-db-worker-lone-write-skips-savepoint ()
  "A result written on its own pays for no savepoint.
Its transaction already rolls back on failure, and a savepoint
journals every page the write touches, which is costly for a big
file.  A group of several results takes one savepoint per file."
  (vulpea-db-worker-test--with-notes paths '("lone-a" "lone-b" "lone-c")
    (vulpea-db-worker-test--as-worker
      (vulpea-db-worker-test--request (car paths))
      (vulpea-db-worker--handle-message '(flush))
      (should (equal (mapcar #'car replies) '(written)))
      (should (= savepoints 0))
      (mapc #'vulpea-db-worker-test--request (cdr paths))
      (vulpea-db-worker--handle-message '(flush))
      (should (equal (mapcar #'car replies) '(written written written)))
      (should (= savepoints 2)))))

(ert-deftest vulpea-db-worker-grouped-writes-respect-budget ()
  "A group is written once its results took the write budget to parse.
The write lock is not held while parsing, so a long run of requests
commits along the way instead of waiting for the flush."
  (vulpea-db-worker-test--with-notes paths '("budget-a" "budget-b")
    (vulpea-db-worker-test--as-worker
      (let ((vulpea-db-worker--write-budget 0))
        (vulpea-db-worker-test--request (car paths))
        (should (equal (mapcar #'car replies) '(written)))
        (vulpea-db-worker-test--request (cadr paths))
        (should (equal (mapcar #'car replies) '(written written)))
        (should (= commits 2))))))

(ert-deftest vulpea-db-worker-grouped-write-failure-is-isolated ()
  "A file whose write fails takes back only its own writes.
The others in the group are still written and committed."
  (vulpea-db-worker-test--with-notes paths '("iso-a" "iso-b" "iso-c")
    (vulpea-db-worker-test--as-worker
      (let ((bad (nth 1 paths)))
        (cl-letf* ((orig (symbol-function 'vulpea-db--apply-parse-ctx))
                   ((symbol-function 'vulpea-db--apply-parse-ctx)
                    (lambda (ctx &rest args)
                      (prog1 (apply orig ctx args)
                        (when (equal (vulpea-parse-ctx-path ctx) bad)
                          (error "Simulated failure"))))))
          (mapc #'vulpea-db-worker-test--request paths)
          (vulpea-db-worker--handle-message '(flush)))
        (should (equal (mapcar #'car replies) '(written error written)))
        (should (vulpea-db-get-by-id "iso-a"))
        (should-not (vulpea-db-get-by-id "iso-b"))
        (should-not (vulpea-db--get-file-hash bad))
        (should (vulpea-db-get-by-id "iso-c"))))))

(ert-deftest vulpea-db-worker-grouped-write-detects-conflict ()
  "A grouped result loses against a re-index that landed before the flush.
The file whose stored stamp moved is answered `stale' and keeps the
newer data; the rest of the group is written."
  (vulpea-db-worker-test--with-notes paths '("cas-a" "cas-b")
    (vulpea-db-worker-test--as-worker
      (let ((moved (cadr paths)))
        (mapc #'vulpea-db-worker-test--request paths)
        (with-temp-file moved
          (insert ":PROPERTIES:\n:ID: cas-b\n:END:\n#+TITLE: Newer\n"))
        (vulpea-db-update-file moved)
        (vulpea-db-worker--handle-message '(flush))
        (should (equal (mapcar #'car replies) '(written stale)))
        (should (vulpea-db-get-by-id "cas-a"))
        (should (equal (vulpea-note-title (vulpea-db-get-by-id "cas-b"))
                       "Newer"))))))

(ert-deftest vulpea-db-worker-other-message-flushes-group ()
  "Any other message writes and answers the pending group first.
Replies keep request order, and a streamed result never interleaves
with the group's answers."
  (vulpea-db-worker-test--with-notes paths '("order-a" "order-b")
    (vulpea-db-worker-test--as-worker
      (vulpea-db-worker-test--request (car paths))
      (should-not replies)
      (vulpea-db-worker--handle-message `(parse ,(cadr paths)))
      (should (equal (mapcar #'car replies)
                     '(written begin file-node done)))
      (should (vulpea-db-get-by-id "order-a")))))

(ert-deftest vulpea-db-worker-settings-announce-grouped-writes ()
  "The settings message tells the worker that flushes will come.
A worker only groups when told: one started by a main process that
never sends flush answers every request at once."
  (should (plist-get (nth 4 (vulpea-db-worker--settings-form))
                     :grouped-writes))
  (let ((vulpea-db-worker--grouped-writes nil)
        (vulpea-db-worker--version-mismatch nil))
    (cl-letf (((symbol-function 'vulpea-db-worker--reply) #'ignore))
      (vulpea-db-worker--apply-settings
       nil (org-link-types) nil
       (list :db-version vulpea-db-version
             :parser-epoch vulpea-db-parser-epoch
             :grouped-writes t))
      (should vulpea-db-worker--grouped-writes)
      (vulpea-db-worker--apply-settings
       nil (org-link-types) nil
       (list :db-version vulpea-db-version
             :parser-epoch vulpea-db-parser-epoch))
      (should-not vulpea-db-worker--grouped-writes))))

(ert-deftest vulpea-db-worker-settings-announce-integer-mtimes ()
  "The settings message tells the worker to send mtimes as integers.
A worker only does so when told: a main process running older code
compares the mtime it gets with `equal' against a float."
  (should (plist-get (nth 4 (vulpea-db-worker--settings-form))
                     :integer-mtimes))
  (let ((vulpea-db-worker--integer-mtimes nil)
        (vulpea-db-worker--version-mismatch nil))
    (cl-letf (((symbol-function 'vulpea-db-worker--reply) #'ignore))
      (vulpea-db-worker--apply-settings
       nil (org-link-types) nil
       (list :db-version vulpea-db-version
             :parser-epoch vulpea-db-parser-epoch
             :integer-mtimes t))
      (should vulpea-db-worker--integer-mtimes)
      (vulpea-db-worker--apply-settings
       nil (org-link-types) nil
       (list :db-version vulpea-db-version
             :parser-epoch vulpea-db-parser-epoch))
      (should-not vulpea-db-worker--integer-mtimes))))

(ert-deftest vulpea-db-worker-request-flushes-outside-group ()
  "A full-write request is flushed at once unless it is part of a group.
Inside `vulpea-db-worker-with-grouped-requests' one flush follows the
last request."
  (let ((vulpea-db-async-extraction 'full)
        (vulpea-db-note-index-filter-functions nil)
        (vulpea-db-worker--in-flight nil)
        (vulpea-db-worker--in-flight-tail nil)
        (vulpea-db-worker--in-flight-count 0)
        (vulpea-db-worker--sent-link-types (org-link-types))
        (sent nil))
    (cl-letf (((symbol-function 'vulpea-db-worker--ensure) #'ignore)
              ((symbol-function 'vulpea-db-worker--wal-ready-p) (lambda () t))
              ((symbol-function 'process-live-p) (lambda (_) t))
              ((symbol-function 'vulpea-db-worker--send)
               (lambda (form) (setq sent (append sent (list (car form)))))))
      (vulpea-db-worker-request "/tmp/one.org")
      (should (equal sent '(parse-and-write flush)))
      (setq sent nil)
      (vulpea-db-worker-with-grouped-requests
        (vulpea-db-worker-request "/tmp/a.org")
        (vulpea-db-worker-request "/tmp/b.org")
        (should (equal sent '(parse-and-write parse-and-write))))
      (should (equal sent '(parse-and-write parse-and-write flush)))
      ;; A group that sent nothing owes no flush
      (setq sent nil)
      (vulpea-db-worker-with-grouped-requests nil)
      (should-not sent))))

(ert-deftest vulpea-db-worker-full-write-group-end-to-end ()
  "A group of requests through a live worker lands like single ones.
Every file is applied, the tables match synchronous indexing, and
the note ids are registered with org-id."
  (vulpea-db-worker-test--with-notes paths '("e2e-a" "e2e-b" "e2e-c")
    (let ((org-id-track-globally t)
          (org-id-locations (make-hash-table :test #'equal))
          (org-id-files nil)
          sync-dump full-dump)
      (vulpea-test--with-temp-db
        (vulpea-db)
        (mapc #'vulpea-db-update-file paths)
        (setq sync-dump (vulpea-db-worker-test--db-dump)))
      (vulpea-test--with-temp-db
        (vulpea-db)
        (let ((vulpea-db-async-extraction 'full)
              (vulpea-db-note-index-filter-functions nil)
              statuses)
          (let ((vulpea-db-worker-done-functions
                 (list (lambda (_path status _count)
                         (push status statuses)))))
            (vulpea-db-worker-with-grouped-requests
              (mapc #'vulpea-db-worker-request paths))
            (vulpea-db-worker-test--wait))
          (should (equal statuses '(applied applied applied)))
          (setq full-dump (vulpea-db-worker-test--db-dump))
          (should (equal (gethash "e2e-b" org-id-locations)
                         (abbreviate-file-name (nth 1 paths))))))
      (dolist (table '(:notes :tags :links :meta :properties :files))
        (should (equal (plist-get sync-dump table)
                       (plist-get full-dump table)))))))

(ert-deftest vulpea-db-worker-filters-inert-logic ()
  "Full-write activates when index filters provably cannot matter.
The schema-validation filter is installed unconditionally at load;
it only counts as active when schemas are registered with a
non-silent action."
  (let ((vulpea-db-async-extraction 'full))
    ;; No filters at all
    (let ((vulpea-db-note-index-filter-functions nil))
      (should (vulpea-db-worker--full-write-p)))
    ;; Only the schema filter, no schemas registered: inert
    (let ((vulpea-db-note-index-filter-functions
           '(vulpea-db-schema-validation--filter))
          (vulpea-schema--registry (make-hash-table :test 'eq)))
      (should (vulpea-db-worker--full-write-p)))
    ;; Only the schema filter, silent action: inert even with schemas
    (let ((vulpea-db-note-index-filter-functions
           '(vulpea-db-schema-validation--filter))
          (vulpea-db-schema-validation-action 'silent))
      (should (vulpea-db-worker--full-write-p)))
    ;; A foreign filter: never inert
    (let ((vulpea-db-note-index-filter-functions (list #'ignore)))
      (should-not (vulpea-db-worker--full-write-p)))))

(ert-deftest vulpea-db-worker-guarded-apply-detects-conflict ()
  "A worker result loses against a concurrent programmatic re-index.
Deterministic replay of the full-write race: capture a parse result
and the stored stamp, let a synchronous `vulpea-db-update-file' land
newer content, then apply the old result through the guard - it must
report a conflict and leave the newer data untouched."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: cas-id\n:END:\n#+TITLE: V1\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      ;; The worker's view: stamp and parse result of V1
      (let ((stored (vulpea-db--get-file-hash path))
            (ctx (vulpea-db--parse-file path)))
        ;; Programmatic update to V2 lands first (vino's pattern)
        (with-temp-buffer
          (insert ":PROPERTIES:\n:ID: cas-id\n:END:\n#+TITLE: V2\n")
          (write-region (point-min) (point-max) path nil 'silent))
        (vulpea-db-update-file path)
        ;; The worker's late write must detect the moved stamp
        (should (eq 'conflict (vulpea-db-worker--apply-guarded ctx stored)))
        (should (equal "V2" (vulpea-note-title
                             (vulpea-db-get-by-id "cas-id"))))
        ;; And with an up-to-date stamp the guard applies normally
        (let ((stored2 (vulpea-db--get-file-hash path))
              (ctx2 (vulpea-db--parse-file path)))
          (should (equal 1 (vulpea-db-worker--apply-guarded ctx2 stored2))))))))

(ert-deftest vulpea-db-worker-programmatic-write-wins ()
  "Read-your-writes survives an in-flight worker request (mode t).
A file is sent to the worker, then rewritten and synchronously
re-indexed before the worker answers.  The programmatic content must
be readable immediately and still be there after the worker settles."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: race-id\n:END:\n#+TITLE: V1\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      (vulpea-db-worker-request path)
      ;; Programmatic rewrite while the request is in flight
      (with-temp-buffer
        (insert ":PROPERTIES:\n:ID: race-id\n:END:\n#+TITLE: V2\n")
        (write-region (point-min) (point-max) path nil 'silent))
      (vulpea-db-update-file path)
      ;; Read-your-writes, right now
      (should (equal "V2" (vulpea-note-title (vulpea-db-get-by-id "race-id"))))
      (vulpea-db-worker-test--wait)
      ;; And after the worker settled (stale results discarded)
      (should (equal "V2" (vulpea-note-title
                           (vulpea-db-get-by-id "race-id")))))))

(ert-deftest vulpea-db-worker-programmatic-write-wins-full-mode ()
  "Read-your-writes survives an in-flight full-write request.
Same race as `vulpea-db-worker-programmatic-write-wins', but the
worker owns the database write - the transaction guard must keep the
programmatic content authoritative."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: race-full-id\n:END:\n#+TITLE: V1\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-async-extraction 'full)
            (vulpea-db-note-index-filter-functions nil))
        (vulpea-db-update-file path)
        (vulpea-db-worker-request path)
        (with-temp-buffer
          (insert ":PROPERTIES:\n:ID: race-full-id\n:END:\n#+TITLE: V2\n")
          (write-region (point-min) (point-max) path nil 'silent))
        (vulpea-db-update-file path)
        (should (equal "V2" (vulpea-note-title
                             (vulpea-db-get-by-id "race-full-id"))))
        (vulpea-db-worker-test--wait)
        (should (equal "V2" (vulpea-note-title
                             (vulpea-db-get-by-id "race-full-id"))))))))

(ert-deftest vulpea-db-worker-force-reapplies-unchanged-content ()
  "A forced request re-applies even when the content hash matches.
Force re-index exists for parser or settings changes: content is
identical, but extraction output is not, so the unchanged-content
shortcut must be skipped.  Covers mode t."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: force-id\n:END:\n#+TITLE: Force\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      (let (statuses)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_path status _count)
                       (push status statuses)))))
          ;; Non-force on unchanged content: stamps only
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait)
          ;; Forced: must re-apply
          (vulpea-db-worker-request path 'force)
          (vulpea-db-worker-test--wait))
        (should (equal (nreverse statuses) '(unchanged applied)))))))

(ert-deftest vulpea-db-worker-force-reapplies-unchanged-content-full-mode ()
  "Forced requests re-apply in full-write mode too."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: force-full-id\n:END:\n#+TITLE: ForceFull\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-async-extraction 'full)
            (vulpea-db-note-index-filter-functions nil)
            statuses)
        (vulpea-db-update-file path)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_path status _count)
                       (push status statuses)))))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait)
          (vulpea-db-worker-request path 'force)
          (vulpea-db-worker-test--wait))
        (should (equal (nreverse statuses) '(unchanged applied)))))))

(ert-deftest vulpea-db-worker-force-survives-crash-requeue ()
  "Force marks are preserved when a dead worker's files are re-queued."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: force-crash-id\n:END:\n#+TITLE: FC\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      (let (statuses)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_path status _count)
                       (push status statuses)))))
          (vulpea-db-worker-request path 'force)
          ;; Kill the worker before it can answer
          (let ((proc vulpea-db-worker--process))
            (delete-process proc)
            (while (process-live-p proc)
              (accept-process-output nil 0.05)))
          ;; The sentinel re-queues; without autosync it goes straight
          ;; back to a fresh worker, force mark intact
          (vulpea-db-worker-test--wait))
        ;; Content unchanged, so only a preserved force mark explains
        ;; an `applied' result
        (should (memq 'applied statuses))))))

(ert-deftest vulpea-db-sync-force-scan-routes-through-worker ()
  "A force directory scan dispatches to the worker when async is on.
This is the parser-epoch migration path: it must re-apply every file
\(not stamp them as unchanged) without the blocking loop."
  (let* ((dir (make-temp-file "vulpea-force-scan" t))
         (vulpea-db-async-extraction t))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (dotimes (i 3)
            (with-temp-file (expand-file-name (format "note-%d.org" i) dir)
              (insert (format ":PROPERTIES:\n:ID: scan-%d\n:END:\n#+TITLE: N%d\n" i i))))
          ;; Everything indexed and up to date
          (dolist (f (directory-files dir t "\\.org\\'"))
            (vulpea-db-update-file f))
          ;; Force scan with autosync-like async processing.  The queue
          ;; counts what it sends the worker, and the handler that counts
          ;; it back down is not among the done functions here: keep the
          ;; counts local, or later tests start with files in flight.
          (let (statuses)
            (let ((vulpea-db-worker-done-functions
                   (list (lambda (_path status _count)
                           (push status statuses))))
                  (vulpea-db-autosync-mode t)
                  (vulpea-db-sync-verbose nil)
                  (vulpea-db-sync--async-dispatched 0)
                  (vulpea-db-sync--async-applied 0)
                  (vulpea-db-sync--async-unchanged 0)
                  (vulpea-db-sync--async-completed 0)
                  (vulpea-db-sync--async-start-time nil)
                  (vulpea-db-sync--announced nil))
              (vulpea-db-sync-update-directory dir 'force)
              ;; Drain the queue manually (no timers in batch tests)
              (while vulpea-db-sync--queue
                (vulpea-db-sync--process-queue))
              (vulpea-db-worker-test--wait))
            ;; Every file re-applied despite unchanged content
            (should (equal statuses '(applied applied applied))))
          (vulpea-db-worker-stop))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-ast-free-extractor-allows-async ()
  "Extractors that declare no AST dependency do not disable async.
An attachment-style extractor reads only note data and writes its own
table; with :requires-ast nil the worker handles the file, extraction
stays at element granularity, and the extractor still runs in the
main process during apply."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: attach-note\n:END:\n#+TITLE: A\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db--extractors nil)
            (extractor-ran nil))
        (vulpea-db-register-extractor
         (make-vulpea-extractor
          :name 'test-attachments
          :version 1
          :requires-ast nil
          :schema '((test-attachments
                     [(note-id :not-null) (file :not-null)]
                     (:primary-key [note-id file])))
          :extract-fn (lambda (ctx note-data)
                        ;; AST-free contract: ctx may carry no AST
                        (setq extractor-ran (null (vulpea-parse-ctx-ast ctx)))
                        (emacsql (vulpea-db)
                                 [:insert :into test-attachments :values $v1]
                                 (vector (plist-get note-data :id) "file.png"))
                        note-data)))
        ;; Async is allowed, element granularity preserved
        (should (vulpea-db-worker-can-handle-p path))
        (should (eq 'element (vulpea-db--effective-granularity)))
        ;; But full-write is not: the extractor function only exists here
        (let ((vulpea-db-async-extraction 'full))
          (should-not (vulpea-db-worker--full-write-p)))
        ;; End to end through the worker: extractor ran on the main side
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (should extractor-ran)
        (should (equal '(("attach-note" "file.png"))
                       (emacsql (vulpea-db)
                                [:select [note-id file]
                                 :from test-attachments])))))))

(ert-deftest vulpea-db-worker-worker-safe-extractor-runs-in-worker ()
  "A :worker-safe extractor runs inside the worker in full-write mode.
The extractor function lives in a library the worker loads
\(:worker-lib); it records the executing process id in its table, so
the test can prove the work happened in the subprocess."
  (let ((lib (make-temp-file "vulpea-worker-ext-" nil ".el"
                             "(require 'vulpea-db)\n(require 'emacsql)\n(defun vulpea-test-worker-ext-fn (_ctx note-data)\n  (emacsql (vulpea-db)\n           [:insert :into worker-ext :values $v1]\n           (vector (plist-get note-data :id)\n                   (number-to-string (emacs-pid))))\n  note-data)\n")))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: worker-ext-note\n:END:\n#+TITLE: W\n"
      (unwind-protect
          (vulpea-test--with-temp-db
            (vulpea-db)
            (let ((vulpea-db--extractors nil)
                  (vulpea-db-async-extraction 'full)
                  (vulpea-db-note-index-filter-functions nil)
                  statuses)
              ;; Define the fn locally too (registration side)
              (load lib nil t)
              (vulpea-db-register-extractor
               (make-vulpea-extractor
                :name 'worker-ext
                :version 1
                :requires-ast nil
                :worker-safe t
                :worker-lib lib
                :schema '((worker-ext
                           [(note-id :not-null) (pid :not-null)]))
                :extract-fn #'vulpea-test-worker-ext-fn))
              (should (vulpea-db-worker--full-write-p))
              (let ((vulpea-db-worker-done-functions
                     (list (lambda (_path status _count)
                             (push status statuses)))))
                (vulpea-db-worker-request path)
                (vulpea-db-worker-test--wait))
              (should (equal statuses '(applied)))
              (let ((row (car (emacsql (vulpea-db)
                                       [:select [note-id pid]
                                        :from worker-ext]))))
                (should (equal (car row) "worker-ext-note"))
                ;; Ran in the worker, not in this process
                (should-not (equal (cadr row)
                                   (number-to-string (emacs-pid)))))))
        (delete-file lib)))))

(ert-deftest vulpea-db-worker-worker-safe-extractor-note-data-persisted ()
  "Core-field contributions persist when the extractor runs in the worker.
A :worker-safe extractor that adds a link to note-data in full-write
mode must land it in both the normalized links table and the
materialized notes.links column, written through the worker's own
connection."
  (let ((lib (make-temp-file "vulpea-worker-linkext-" nil ".el"
                             "(defun vulpea-test-worker-linkext-fn (_ctx note-data)\n  (plist-put note-data :links\n             (append (plist-get note-data :links)\n                     (list (list :dest \"worker-dest\" :type \"id\"\n                                 :pos 1 :description \"W\"))))\n  note-data)\n")))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: worker-link-note\n:END:\n#+TITLE: WL\n"
      (unwind-protect
          (vulpea-test--with-temp-db
            (vulpea-db)
            (let ((vulpea-db--extractors nil)
                  (vulpea-db-async-extraction 'full)
                  (vulpea-db-note-index-filter-functions nil)
                  statuses)
              (load lib nil t)
              (vulpea-db-register-extractor
               (make-vulpea-extractor
                :name 'worker-linkext
                :version 1
                :requires-ast nil
                :worker-safe t
                :worker-lib lib
                :extract-fn #'vulpea-test-worker-linkext-fn))
              (should (vulpea-db-worker--full-write-p))
              (let ((vulpea-db-worker-done-functions
                     (list (lambda (_path status _count)
                             (push status statuses)))))
                (vulpea-db-worker-request path)
                (vulpea-db-worker-test--wait))
              (should (equal statuses '(applied)))
              ;; Normalized links table
              (should (equal '(("worker-link-note" "worker-dest" "id"))
                             (emacsql (vulpea-db)
                                      [:select [source dest type]
                                       :from links
                                       :where (= source $s1)]
                                      "worker-link-note")))
              ;; Materialized notes.links column
              (let ((links-json
                     (caar (emacsql (vulpea-db)
                                    [:select [links] :from notes
                                     :where (= id $s1)]
                                    "worker-link-note"))))
                (should (stringp links-json))
                (should (string-match-p "worker-dest" links-json)))))
        (delete-file lib)))))

(ert-deftest vulpea-db-worker-worker-safe-extractor-sees-nil-ast ()
  "The nil-AST guarantee holds inside the worker too.
A worker-safe extractor without :requires-ast t runs in the worker
process, where a parsed tree actually exists - the stripping in
`vulpea-db--run-extractors' must hide it there as well, so the
guarantee stays deterministic in every mode."
  (let ((lib (make-temp-file "vulpea-worker-nilast-" nil ".el"
                             "(require 'vulpea-db)\n(require 'emacsql)\n(defun vulpea-test-worker-nilast-fn (ctx note-data)\n  (emacsql (vulpea-db)\n           [:insert :into worker-nilast :values $v1]\n           (vector (plist-get note-data :id)\n                   (if (vulpea-parse-ctx-ast ctx) \"ast\" \"nil\")))\n  note-data)\n")))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: nilast-note\n:END:\n#+TITLE: N\n"
      (unwind-protect
          (vulpea-test--with-temp-db
            (vulpea-db)
            (let ((vulpea-db--extractors nil)
                  (vulpea-db-async-extraction 'full)
                  (vulpea-db-note-index-filter-functions nil)
                  statuses)
              ;; Define the fn locally too (registration side)
              (load lib nil t)
              (vulpea-db-register-extractor
               (make-vulpea-extractor
                :name 'worker-nilast
                :version 1
                :requires-ast nil
                :worker-safe t
                :worker-lib lib
                :schema '((worker-nilast
                           [(note-id :not-null) (ast :not-null)]))
                :extract-fn #'vulpea-test-worker-nilast-fn))
              (should (vulpea-db-worker--full-write-p))
              (let ((vulpea-db-worker-done-functions
                     (list (lambda (_path status _count)
                             (push status statuses)))))
                (vulpea-db-worker-request path)
                (vulpea-db-worker-test--wait))
              (should (equal statuses '(applied)))
              (should (equal '(("nilast-note" "nil"))
                             (emacsql (vulpea-db)
                                      [:select [note-id ast]
                                       :from worker-nilast])))))
        (delete-file lib)))))

(ert-deftest vulpea-db-worker-worker-safe-unresolved-degrades ()
  "A worker-safe extractor the worker cannot resolve degrades safely.
Without a loadable :worker-lib the worker falls back to streaming the
results, and the extractor runs in the main process instead - no
notes are lost, no extractor output is lost."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: unresolved-note\n:END:\n#+TITLE: U\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db--extractors nil)
            (vulpea-db-async-extraction 'full)
            (vulpea-db-note-index-filter-functions nil)
            (ran-in-main nil)
            statuses)
        (fset 'vulpea-test-unresolved-fn
              (lambda (_ctx note-data)
                (setq ran-in-main t)
                note-data))
        (vulpea-db-register-extractor
         (make-vulpea-extractor
          :name 'unresolved-ext
          :version 1
          :requires-ast nil
          :worker-safe t
          ;; No :worker-lib and the fn is not defined in the worker
          :extract-fn 'vulpea-test-unresolved-fn))
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_path status _count)
                       (push status statuses)))))
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait))
        (should (equal statuses '(applied)))
        (should ran-in-main)
        (should (= 1 (caar (emacsql (vulpea-db)
                                    [:select (funcall count *)
                                     :from notes :where (= id $s1)]
                                    "unresolved-note"))))))))

(ert-deftest vulpea-db-worker-mixed-extractors-block-full-write ()
  "One non-worker-safe extractor is enough to block full-write."
  (let ((vulpea-db-async-extraction 'full)
        (vulpea-db-note-index-filter-functions nil)
        (vulpea-db--extractors
         (list (make-vulpea-extractor
                :name 'safe :requires-ast nil :worker-safe t
                :extract-fn #'ignore)
               (make-vulpea-extractor
                :name 'unsafe :requires-ast nil
                :extract-fn #'ignore))))
    (should-not (vulpea-db-worker--full-write-p))))

(ert-deftest vulpea-db-worker-ast-extractor-still-disables-async ()
  "Extractors declaring :requires-ast t keep the conservative behavior."
  (let ((vulpea-db-parse-granularity 'element)
        (vulpea-db--extractors
         (list (make-vulpea-extractor
                :name 'needs-ast
                :version 1
                :requires-ast t
                :extract-fn #'ignore))))
    (should-not (vulpea-db-worker-can-handle-p "/tmp/note.org"))
    (should (eq 'object (vulpea-db--effective-granularity)))))

(ert-deftest vulpea-db-worker-undeclared-extractor-stays-async ()
  "An extractor without a :requires-ast declaration keeps async alive.
Fast by default: it runs in the main process against a nil-AST
context, and extraction stays at element granularity."
  (let ((vulpea-db-parse-granularity 'element)
        (vulpea-db--extractors
         (list (make-vulpea-extractor
                :name 'undeclared
                :version 1
                :extract-fn #'ignore))))
    (should (vulpea-db-worker-can-handle-p "/tmp/note.org"))
    (should (eq 'element (vulpea-db--effective-granularity)))))

(ert-deftest vulpea-db-worker-threshold-routing ()
  "The size threshold routes small files to the synchronous path."
  (let ((path (vulpea-test--create-temp-org-file
               ":PROPERTIES:\n:ID: tiny-id\n:END:\n#+TITLE: Tiny\n")))
    (unwind-protect
        (progn
          ;; nil threshold: everything goes to the worker
          (let ((vulpea-db-async-extraction-threshold nil))
            (should (vulpea-db-worker-should-handle-p path)))
          ;; Threshold above the file size: stays synchronous
          (let ((vulpea-db-async-extraction-threshold (* 1024 1024)))
            (should-not (vulpea-db-worker-should-handle-p path)))
          ;; Threshold below the file size: goes to the worker
          (let ((vulpea-db-async-extraction-threshold 1))
            (should (vulpea-db-worker-should-handle-p path))))
      (delete-file path))))

(ert-deftest vulpea-db-sync-async-completion-message ()
  "The background-sync summary fires when work actually lands.
Dispatch bumps the in-flight counter; terminal statuses drain it;
the summary is emitted exactly once, with honest numbers, when the
last file completes.  A requeued file counts anew on re-dispatch."
  (require 'vulpea-db-sync)
  (let ((vulpea-db-sync--async-dispatched 3)
        (vulpea-db-sync--async-applied 0)
        (vulpea-db-sync--async-unchanged 0)
        (vulpea-db-sync--async-start-time (current-time))
        ;; A sync of three files was announced when it started
        (vulpea-db-sync--announced t)
        ;; A requeued file is back on the queue before its reply is
        ;; announced
        (vulpea-db-sync--queue (list (cons "/tmp/c.org" (float-time))))
        (vulpea-db-sync--processing nil)
        (vulpea-db-sync-verbose t)
        (messages nil))
    (cl-letf (((symbol-function 'vulpea-db-sync--message)
               (lambda (format-string &rest args)
                 (push (apply #'format format-string args) messages))))
      (vulpea-db-sync--worker-done "/tmp/a.org" 'applied 5)
      (vulpea-db-sync--worker-done "/tmp/b.org" 'unchanged nil)
      (should (null messages))          ; nothing until the last one
      (vulpea-db-sync--worker-done "/tmp/c.org" 'requeued nil)
      ;; requeued is terminal for this burst: summary fires now
      (should (= 1 (length messages)))
      (should (string-match-p "background sync complete - 2 files (1 updated, 1 unchanged"
                              (car messages)))
      ;; counters reset for the next burst
      (should (zerop vulpea-db-sync--async-dispatched))
      (should (zerop vulpea-db-sync--async-applied))
      ;; The requeued file is still part of the sync, which goes on
      (should vulpea-db-sync--announced))))

(ert-deftest vulpea-db-worker-respawn-before-sentinel-salvages ()
  "A request racing a dead worker's deferred sentinel loses no files.
Reproduces the timer-before-sentinel window: the worker dies with a
file in flight, its sentinel is prevented from running (as Emacs
defers it), and a new request arrives.  --ensure must salvage the
dead worker's in-flight file - both files end up indexed."
  (let ((file-a (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: salvage-a\n:END:\n#+TITLE: A\n"))
        (file-b (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: salvage-b\n:END:\n#+TITLE: B\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          ;; Dispatch A, then simulate death-without-sentinel: kill the
          ;; process with its sentinel neutralized, exactly the state
          ;; --ensure observes when a timer beats the sentinel
          (vulpea-db-worker-request file-a)
          (let ((w1 vulpea-db-worker--process))
            (set-process-sentinel w1 #'ignore)
            (delete-process w1)
            (while (process-live-p w1)
              (accept-process-output nil 0.05)))
          (should (equal vulpea-db-worker--in-flight (list file-a)))
          ;; The next request must salvage A before spawning W2
          (vulpea-db-worker-request file-b)
          (vulpea-db-worker-test--wait)
          (dolist (id '("salvage-a" "salvage-b"))
            (should (= 1 (caar (emacsql (vulpea-db)
                                        [:select (funcall count *)
                                         :from notes :where (= id $s1)]
                                        id))))))
      (vulpea-db-worker-stop)
      (delete-file file-a)
      (delete-file file-b))))

(ert-deftest vulpea-db-worker-stale-sentinel-ignored ()
  "A dead worker's deferred sentinel must not clobber its replacement.
After the replacement worker W2 is live with work in flight, firing
W1's sentinel by hand (as Emacs eventually does) must not reset the
process, the in-flight list, or re-enqueue W2's files."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: stale-sentinel-note\n:END:\n#+TITLE: S\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-worker--ensure)
      (let ((w1 vulpea-db-worker--process))
        ;; Replace W1 the way the salvage path does
        (set-process-sentinel w1 #'ignore)
        (delete-process w1)
        (while (process-live-p w1)
          (accept-process-output nil 0.05))
        (vulpea-db-worker-request path)
        (let ((w2 vulpea-db-worker--process)
              (in-flight (copy-sequence vulpea-db-worker--in-flight))
              (requeued nil))
          (should-not (eq w1 w2))
          ;; Fire W1's stale sentinel by hand against the guard
          (let ((vulpea-db-worker-done-functions
                 (list (lambda (_p status _c)
                         (when (eq status 'requeued)
                           (setq requeued t))))))
            (vulpea-db-worker--sentinel w1 "killed\n"))
          ;; W2 and its state must be untouched
          (should (eq vulpea-db-worker--process w2))
          (should (equal vulpea-db-worker--in-flight in-flight))
          (should-not requeued)
          (vulpea-db-worker-test--wait))))))

(ert-deftest vulpea-db-worker-stale-filter-output-discarded ()
  "Output from a replaced worker process must not reach dispatch.
A stale process draining its pipe into the shared assembly state
would corrupt the current worker's stream."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (unwind-protect
        (progn
          (vulpea-db-worker--ensure)
          (let ((current vulpea-db-worker--current))
            ;; A begin line from a non-current process is ignored
            (vulpea-db-worker--filter
             'not-the-current-process "(begin \"/tmp/ghost.org\")\n")
            (should (equal vulpea-db-worker--current current))))
      (vulpea-db-worker-stop))))

(ert-deftest vulpea-db-worker-dispatch-error-does-not-drop-later-lines ()
  "An error handling one protocol line must not swallow the rest.
Two done messages arrive in one chunk; the first apply errors (hook
signals); the second file must still complete."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: after-error-note\n:END:\n#+TITLE: AE\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-worker--ensure)
      (let ((proc vulpea-db-worker--process)
            (completed nil))
        ;; Fake two in-flight entries
        (vulpea-db-worker--forget "/tmp/nonexistent-a.org") ; no-op, keeps state sane
        (let ((vulpea-db-worker-done-functions
               (list (lambda (p status _c)
                       (when (equal p path)
                         (setq completed status))
                       (when (equal p "/tmp/error-note.org")
                         (error "boom"))))))
          ;; First line errors in the hook, second must still apply.
          ;; missing file -> 'missing status for the first
          (vulpea-db-worker--filter
           proc
           (concat "(done \"/tmp/error-note.org\" \"h\" 1.0 10)\n"
                   (format "(begin %S)\n" path)
                   (format "(file-node (:id \"after-error-note\" :title \"AE\"))\n")
                   (format "(done %S \"hash\" %s %d)\n"
                           path
                           (float-time (file-attribute-modification-time
                                        (file-attributes path)))
                           (file-attribute-size (file-attributes path))))))
        (should (eq completed 'applied))))))

(defun vulpea-db-worker-test--floats (form)
  "Return the floats anywhere inside FORM."
  (cond ((floatp form) (list form))
        ((consp form) (append (vulpea-db-worker-test--floats (car form))
                              (vulpea-db-worker-test--floats (cdr form))))
        ((vectorp form) (mapcan #'vulpea-db-worker-test--floats form))))

(ert-deftest vulpea-db-worker-replies-carry-no-floats ()
  "Worker replies carry no floats, so their text reads the same anywhere.
The main process reads replies with the Lisp reader, which parses a
float with the C numeric locale: under a decimal-comma locale
\"1761428683.25\" reads as 1761428683.0, so a float mtime never
matched the file and the file was re-requested forever.  See
vulpea#579."
  (vulpea-db-worker-test--with-notes paths '("float-a" "float-b")
    (set-file-times (car paths) (seconds-to-time 1761428683.25))
    (let* ((vulpea-db-worker--integer-mtimes t)
           (streamed (car (read-from-string
                          (car (last (split-string
                                      (vulpea-db-worker-test--replies
                                       (list (car paths)))
                                      "\n" t)))))))
      (should (eq (car streamed) 'done))
      (should-not (vulpea-db-worker-test--floats streamed)))
    (vulpea-db-worker-test--as-worker
      (mapc #'vulpea-db-worker-test--request paths)
      (vulpea-db-worker--handle-message '(flush))
      (should (equal (mapcar #'car replies) '(written written)))
      (should-not (vulpea-db-worker-test--floats replies)))))

(ert-deftest vulpea-db-worker-replies-keep-float-mtime-unannounced ()
  "Without the announcement the worker sends the mtime as a float.
A main process running older code compares it with `equal' against
a float, so an integer pair would make every file look stale."
  (vulpea-db-worker-test--with-notes paths '("float-old")
    (set-file-times (car paths) (seconds-to-time 1761428683.25))
    (let* ((vulpea-db-worker--integer-mtimes nil)
           (streamed (car (read-from-string
                           (car (last (split-string
                                       (vulpea-db-worker-test--replies paths)
                                       "\n" t)))))))
      (should (eq (car streamed) 'done))
      (should (equal (nth 3 streamed) 1761428683.25)))))

(ert-deftest vulpea-db-worker-done-reply-takes-integer-mtime ()
  "A streamed result with an integer-pair mtime is applied, not stale."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: integer-mtime-done\n:END:\n#+TITLE: D\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (set-file-times path (seconds-to-time 1761428683.25))
      (vulpea-db-worker--ensure)
      (let (completed)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (p status _c)
                       (when (equal p path)
                         (setq completed status))))))
          (vulpea-db-worker--filter
           vulpea-db-worker--process
           (concat (format "(begin %S)\n" path)
                   "(file-node (:id \"integer-mtime-done\" :title \"D\"))\n"
                   (format "(done %S \"hash\" %S %d)\n"
                           path
                           (time-convert (file-attribute-modification-time
                                          (file-attributes path))
                                         t)
                           (file-attribute-size (file-attributes path)))))
          (vulpea-db-worker-test--wait-results))
        (should (eq completed 'applied))
        (should (equal (plist-get (vulpea-db--get-file-hash path) :mtime)
                       1761428683.25))))))

(ert-deftest vulpea-db-worker-written-reply-takes-integer-mtime ()
  "A written reply with an integer-pair mtime is not re-requested."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: integer-mtime-written\n:END:\n#+TITLE: W\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (set-file-times path (seconds-to-time 1761428683.25))
      (let ((attrs (file-attributes path))
            reenqueued)
        (cl-letf (((symbol-function 'vulpea-db-worker--reenqueue)
                   (lambda (p &rest _) (push p reenqueued))))
          (vulpea-db-worker--dispatch
           (list 'written path "somehash"
                 (time-convert (file-attribute-modification-time attrs) t)
                 (file-attribute-size attrs) 1
                 (list "integer-mtime-written") nil)))
        (should-not reenqueued)))))

(ert-deftest vulpea-db-worker-written-for-vanished-file-removes-ghosts ()
  "A written reply for a file that no longer exists removes its rows.
Reproduces the ghost-note race: a never-indexed file is deleted after
the worker's stat but before its commit; the removal event deleted
nothing (no rows yet), so the written handler must clean up what the
worker committed."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let ((path "/tmp/vulpea-ghost-note-test.org")
          statuses)
      ;; Simulate the worker's commit for a path that does not exist
      (vulpea-db--insert-note
       :id "ghost-id" :path path :level 0 :pos 0 :title "Ghost"
       :properties nil :modified-at "2026-07-06 10:00:00")
      (vulpea-db--update-file-hash path "somehash" 1.0 10)
      ;; The written reply arrives; file-attributes is nil
      (let ((vulpea-db-worker-done-functions
             (list (lambda (_p status _c) (push status statuses)))))
        (vulpea-db-worker--dispatch
         (list 'written path "somehash" 1.0 10 1 (list "ghost-id") nil)))
      (should (equal statuses '(missing)))
      (should (= 0 (caar (emacsql (vulpea-db)
                                  [:select (funcall count *)
                                   :from notes :where (= id $s1)]
                                  "ghost-id"))))
      (should (= 0 (caar (emacsql (vulpea-db)
                                  [:select (funcall count *)
                                   :from files :where (= path $s1)]
                                  path)))))))

(ert-deftest vulpea-db-worker-version-mismatch-degrades-to-streaming ()
  "A worker seeing foreign db constants must not open the database.
Simulated on the worker side: apply-settings with a mismatched
db-version sets the guard, and parse-and-write streams results
instead of writing (no written reply, a done reply instead)."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: vmismatch-note\n:END:\n#+TITLE: V\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (vulpea-db-update-file path)
      ;; Run the worker-side handlers in-process with fake constants
      (let ((vulpea-db-worker--version-mismatch nil)
            (replies nil))
        (cl-letf (((symbol-function 'vulpea-db-worker--reply)
                   (lambda (form) (push (car form) replies))))
          (vulpea-db-worker--apply-settings
           nil (org-link-types) nil
           (list :db-version -1 :parser-epoch -1))
          (should vulpea-db-worker--version-mismatch)
          (vulpea-db-worker--handle-parse-and-write path "/tmp/other.db")
          ;; Streaming replies, never a written (no db was opened)
          (should (equal (nreverse replies) '(extractors begin file-node done)))
          (should-not (member 'written replies)))))))

(ert-deftest vulpea-db-worker-watchdog-kills-silent-worker ()
  "The watchdog kills a worker that goes silent with work in flight.
Simulated by backdating last-activity past the timeout; the salvage
path must re-enqueue the in-flight file, and two consecutive hang
kills must mark the worker broken."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: hang-note\n:END:\n#+TITLE: H\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-worker-hang-timeout 300)
            (vulpea-db-worker--hang-kills 0)
            (vulpea-db-worker--broken nil)
            statuses)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_p status _c) (push status statuses)))))
          (vulpea-db-worker-request path)
          ;; Backdate: worker "silent" for longer than the timeout
          (setq vulpea-db-worker--last-activity (- (float-time) 301))
          (let ((w1 vulpea-db-worker--process))
            (vulpea-db-worker--watchdog)
            (should (= 1 vulpea-db-worker--hang-kills))
            ;; The kill triggers salvage via sentinel
            (while (process-live-p w1)
              (accept-process-output nil 0.05))
            (sit-for 0.2))
          (should (memq 'requeued statuses))
          ;; Second consecutive hang marks broken
          (setq vulpea-db-worker--last-activity (- (float-time) 301))
          (let ((w2 vulpea-db-worker--process))
            (when (process-live-p w2)
              (vulpea-db-worker--watchdog))
            ;; Let the kill's salvage run here: left pending, it would
            ;; requeue this test's file into whatever test runs next
            (while (process-live-p w2)
              (accept-process-output nil 0.05))
            (sit-for 0.2))
          (should (>= vulpea-db-worker--hang-kills 1)))))))

(ert-deftest vulpea-db-worker-spawn-failure-marks-broken ()
  "A worker that cannot start is marked broken with one warning.
Without this, every queued file retried the spawn and printed a
message of its own - thousands of lines on a full scan - while
nothing told the user why.  The files still get indexed, through the
synchronous path."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((paths (mapcar (lambda (i)
                            (vulpea-test--create-temp-org-file
                             (format ":PROPERTIES:\n:ID: spawn-fail-%d\n:END:\n#+title: S%d\n"
                                     i i)))
                          '(1 2 3)))
           (invocation-directory "/nonexistent/vulpea-test-emacs/")
           (vulpea-db-async-extraction t)
           (vulpea-db-worker--broken nil)
           (vulpea-db-sync--queue nil)
           (vulpea-db-sync--queue-tail nil)
           (vulpea-db-sync--queue-set (make-hash-table :test #'equal))
           (vulpea-db-sync--processing nil)
           (warnings 0)
           (dispatch-errors 0))
      (unwind-protect
          (cl-letf* ((orig-message (symbol-function 'message))
                     ((symbol-function 'display-warning)
                      (lambda (&rest _) (setq warnings (1+ warnings))))
                     ((symbol-function 'message)
                      (lambda (fmt &rest args)
                        (when (and fmt (string-prefix-p "Vulpea: Error dispatching" fmt))
                          (setq dispatch-errors (1+ dispatch-errors)))
                        (apply orig-message fmt args))))
            (dolist (path paths)
              (vulpea-db-sync--enqueue path))
            (vulpea-db-sync--process-queue)
            (should vulpea-db-worker--broken)
            (should (= 1 warnings))
            (should (<= dispatch-errors 1))
            (dolist (i '(1 2 3))
              (should (vulpea-db-get-by-id (format "spawn-fail-%d" i)))))
        (vulpea-db-worker-stop)
        (mapc #'delete-file paths)))))

(ert-deftest vulpea-db-worker-learns-link-types-registered-later ()
  "A link type registered after the worker spawned still reaches it.
`org-link-set-parameters' changes `org-link-parameters' in place, so
no variable watcher fires; packages registering types lazily would
otherwise leave the worker indexing their links as fuzzy ones."
  (let ((org-link-parameters (copy-tree org-link-parameters))
        (first (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: late-first\n:END:\n#+title: F\n"))
        (second (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: late-second\n:END:\n#+title: S\n\n[[vulpealate:target]]\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          ;; Spawn the worker before the type exists
          (vulpea-db-worker-request first)
          (vulpea-db-worker-test--wait)
          (org-link-set-parameters "vulpealate")
          (vulpea-db-worker-request second)
          (vulpea-db-worker-test--wait)
          (should (equal (mapcar (lambda (row) (list (nth 1 row) (nth 2 row)))
                                 (plist-get (vulpea-db-worker-test--db-dump)
                                            :links))
                         '(("target" "vulpealate")))))
      (vulpea-db-worker-stop)
      (delete-file first)
      (delete-file second))))

(ert-deftest vulpea-db-worker-refreshes-settings-changed-in-place ()
  "A mirrored setting changed in place reaches the live worker.
Editing a list in place (say `setf' on an `alist-get') fires no
variable watcher; comparing the whole settings message catches it."
  (let ((org-link-abbrev-alist (list (cons "ddg" "https://a.example/%s")))
        (first (vulpea-test--create-temp-org-file
                ":PROPERTIES:\n:ID: inplace-first\n:END:\n#+title: F\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (vulpea-db-worker-request first)
          (vulpea-db-worker-test--wait)
          (setcdr (car org-link-abbrev-alist) "https://b.example/%s")
          (let ((sent nil)
                (send (symbol-function 'vulpea-db-worker--send)))
            (cl-letf (((symbol-function 'vulpea-db-worker--send)
                       (lambda (form)
                         (push form sent)
                         (funcall send form))))
              (vulpea-db-worker-refresh-if-changed)
              (vulpea-db-worker-refresh-if-changed))
            (should (= 1 (length sent)))
            (should (equal (alist-get 'org-link-abbrev-alist
                                      (nth 1 (car sent)))
                           '(("ddg" . "https://b.example/%s"))))))
      (vulpea-db-worker-stop)
      (delete-file first))))

(ert-deftest vulpea-db-worker-completion-resets-hang-counter ()
  "A successful completion proves liveness and resets the hang count."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: alive-note\n:END:\n#+TITLE: A\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-worker--hang-kills 1))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (should (= 0 vulpea-db-worker--hang-kills))))))

(ert-deftest vulpea-db-worker-live-settings-refresh ()
  "A settings variable changed mid-session reaches the live worker.
The variable watcher schedules a debounced refresh; a file extracted
afterwards must honor the new value (plain links dropped)."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: live-settings-note\n:END:\n#+TITLE: L\n\nSee [[id:bt][b]] and https://plain.example.com here.\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      ;; Spawn with plain links ON (dynamic binding so the watcher
      ;; fires on setq below without leaking globally)
      (let ((vulpea-db-index-plain-links t))
        (vulpea-db-worker--ensure)
        ;; Change mid-session; watcher schedules the refresh
        (setq vulpea-db-index-plain-links nil)
        (let ((deadline (+ (float-time) 5)))
          (while (and vulpea-db-worker--refresh-timer
                      (< (float-time) deadline))
            (sit-for 0.1)))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (let ((dests (mapcar #'car
                             (emacsql (vulpea-db)
                                      [:select [dest] :from links
                                       :where (= source $s1)]
                                      "live-settings-note"))))
          (should (member "bt" dests))
          (should-not (member "//plain.example.com" dests)))))))

(ert-deftest vulpea-db-worker-honors-alias-property ()
  "A customized `vulpea-buffer-alias-property' reaches the worker.
The file carries both the default ALIASES property and a custom one;
extraction must read only the property the setting names, in the
worker exactly as in the main process.
https://github.com/d12frosted/vulpea/issues/457"
  (vulpea-db-worker-test--with-file
      (concat ":PROPERTIES:\n"
              ":ID: alias-prop-note\n"
              ":ALIASES: Diff\n"
              ":ROAM_ALIASES: Job\n"
              ":END:\n"
              "#+TITLE: Test\n")
    (let ((vulpea-buffer-alias-property "ROAM_ALIASES")
          sync-dump async-dump)
      ;; Sync reference: the custom property wins
      (vulpea-test--with-temp-db
        (vulpea-db)
        (vulpea-db-update-file path)
        (should (equal '("Job")
                       (vulpea-note-aliases
                        (vulpea-db-get-by-id "alias-prop-note"))))
        (setq sync-dump (vulpea-db-worker-test--db-dump)))
      ;; Async via worker must extract the same aliases
      (vulpea-test--with-temp-db
        (vulpea-db)
        (should (vulpea-db-worker-can-handle-p path))
        (vulpea-db-worker-request path)
        (vulpea-db-worker-test--wait)
        (should (equal '("Job")
                       (vulpea-note-aliases
                        (vulpea-db-get-by-id "alias-prop-note"))))
        (setq async-dump (vulpea-db-worker-test--db-dump)))
      (dolist (table '(:notes :tags :links :meta :properties))
        (should (equal (plist-get sync-dump table)
                       (plist-get async-dump table)))))))

(defun vulpea-db-worker-test--drain-fallbacks ()
  "Run the deferred synchronous fallbacks until none is left."
  (let ((deadline (+ (float-time) 10)))
    (while (and vulpea-db-worker--fallback-queue
                (< (float-time) deadline))
      (sit-for 0.01))))

(ert-deftest vulpea-db-worker-error-falls-back-to-sync ()
  "A file the worker fails on is indexed in the main process instead.
The worker can fail where the session would not - a setting that
names a function only the session defines, a package it does not
load - and a failure must not leave the file out of the database.
The fallback runs from a timer, not inside the reply handler, where
quitting is inhibited and a burst of failures would parse file after
file; the file then counts as applied."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: worker-error-note\n:END:\n#+title: E\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-worker--in-flight (list path))
            (vulpea-db-worker--in-flight-tail nil)
            (vulpea-db-worker--in-flight-count 1)
            (vulpea-db-worker--reported-failures (make-hash-table :test #'equal))
            (vulpea-db-worker--fallback-queue nil)
            statuses)
        (setq vulpea-db-worker--in-flight-tail vulpea-db-worker--in-flight)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_p status _c) (push status statuses))))
              (inhibit-message t))
          (vulpea-db-worker--dispatch `(error ,path "boom"))
          (should-not (vulpea-db-get-by-id "worker-error-note"))
          (vulpea-db-worker-test--drain-fallbacks))
        (should (equal statuses '(applied)))
        (should (vulpea-db-get-by-id "worker-error-note"))))))

(ert-deftest vulpea-db-worker-error-reported-once ()
  "The same worker failure is announced once, not per file.
A setting that breaks the worker breaks it for every file using it,
and a full scan must not print one line per file."
  (vulpea-test--with-temp-db
    (vulpea-db)
    (let* ((paths (mapcar (lambda (i)
                            (vulpea-test--create-temp-org-file
                             (format ":PROPERTIES:\n:ID: once-%d\n:END:\n#+title: O\n" i)))
                          '(1 2 3)))
           (vulpea-db-worker--reported-failures (make-hash-table :test #'equal))
           (vulpea-db-worker--fallback-queue nil)
           (vulpea-db-worker--in-flight nil)
           (vulpea-db-worker--in-flight-tail nil)
           (vulpea-db-worker--in-flight-count 0)
           (messages 0))
      (unwind-protect
          (cl-letf* ((orig (symbol-function 'message))
                     ((symbol-function 'message)
                      (lambda (fmt &rest args)
                        (when (and fmt (string-match-p "worker failed" fmt))
                          (setq messages (1+ messages)))
                        (apply orig fmt args))))
            (dolist (path paths)
              (let ((vulpea-db-worker--in-flight (list path))
                    (vulpea-db-worker--in-flight-tail nil))
                (vulpea-db-worker--dispatch
                 `(error ,path "Symbol's function definition is void: f"))))
            (vulpea-db-worker-test--drain-fallbacks)
            (should (= messages 1))
            (dolist (i '(1 2 3))
              (should (vulpea-db-get-by-id (format "once-%d" i)))))
        (mapc #'delete-file paths)))))

(ert-deftest vulpea-db-worker-fallback-completes-every-dispatch ()
  "Each dispatch that falls back gets its own completion event.
A file saved again while in flight is dispatched twice; the sync
queue counts completions per dispatch and only reports the
background sync done when every one has come back.  The file is
still indexed once."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: twice-in-flight\n:END:\n#+title: T\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-worker--reported-failures (make-hash-table :test #'equal))
            (vulpea-db-worker--fallback-queue nil)
            (vulpea-db-worker--in-flight (list path path))
            (vulpea-db-worker--in-flight-tail nil)
            (vulpea-db-worker--in-flight-count 2)
            (updates 0)
            statuses)
        (setq vulpea-db-worker--in-flight-tail (last vulpea-db-worker--in-flight))
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_p status _c) (push status statuses))))
              (vulpea-db-updated-functions
               (list (lambda (&rest _) (setq updates (1+ updates)))))
              (inhibit-message t))
          (vulpea-db-worker--dispatch `(handback ,path "needs the session"))
          (vulpea-db-worker--dispatch `(handback ,path "needs the session"))
          (vulpea-db-worker-test--drain-fallbacks))
        (should (equal (sort statuses (lambda (a b) (string< a b)))
                       '(applied unchanged)))
        (should (= updates 1))
        (should (vulpea-db-get-by-id "twice-in-flight"))))))

(ert-deftest vulpea-db-worker-stop-drops-pending-fallbacks ()
  "Stopping the worker also drops files waiting for the fallback.
An explicit stop means the caller does not want the work back; left
alone, the timer would index them later, after autosync was turned
off or in another test."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: stopped-fallback\n:END:\n#+title: S\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-worker--fallback-queue nil)
            (vulpea-db-worker--fallback-timer nil))
        (vulpea-db-worker--queue-fallback path)
        ;; Pending fallbacks are unfinished work: diagnose, which
        ;; restarts the worker, must refuse to run meanwhile
        (should (vulpea-db-worker-busy-p))
        (vulpea-db-worker-stop)
        (should-not vulpea-db-worker--fallback-queue)
        (should-not (timerp vulpea-db-worker--fallback-timer))
        (sit-for 0.05)
        (should-not (vulpea-db-get-by-id "stopped-fallback"))))))

(ert-deftest vulpea-db-worker-fallback-completes-dispatch-queued-mid-parse ()
  "A dispatch handed back while its file is being indexed still completes.
The reply handler can run during the synchronous parse (a hook that
waits, a prompt), and a new entry for the same file must not be
swallowed by the run that was already under way."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: mid-parse\n:END:\n#+title: M\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-worker--fallback-queue nil)
            (vulpea-db-worker--fallback-timer nil)
            (queued-again nil)
            statuses)
        (let ((vulpea-db-worker-done-functions
               (list (lambda (_p status _c) (push status statuses))))
              (vulpea-db-updated-functions
               (list (lambda (&rest _)
                       (unless queued-again
                         (setq queued-again t)
                         (vulpea-db-worker--queue-fallback path))))))
          (vulpea-db-worker--queue-fallback path)
          (vulpea-db-worker-test--drain-fallbacks))
        (should (= 2 (length statuses)))
        (should-not vulpea-db-worker--fallback-queue)))))

(ert-deftest vulpea-db-worker-fallback-survives-failing-done-hook ()
  "A done hook that signals does not strand the rest of the queue.
Pending fallbacks count as busy, so a stranded queue would keep the
worker busy for good."
  (let* ((first (vulpea-test--create-temp-org-file
                 ":PROPERTIES:\n:ID: hook-fails-1\n:END:\n#+title: A\n"))
         (second (vulpea-test--create-temp-org-file
                  ":PROPERTIES:\n:ID: hook-fails-2\n:END:\n#+title: B\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (let ((vulpea-db-worker--fallback-queue nil)
                (vulpea-db-worker--fallback-timer nil)
                (calls 0))
            (let ((vulpea-db-worker-done-functions
                   (list (lambda (&rest _)
                           (setq calls (1+ calls))
                           (when (= calls 1) (error "Hook failure")))))
                  (inhibit-message t))
              (vulpea-db-worker--queue-fallback first)
              (vulpea-db-worker--queue-fallback second)
              (vulpea-db-worker-test--drain-fallbacks))
            (should (vulpea-db-get-by-id "hook-fails-2"))
            (should-not (vulpea-db-worker-busy-p))))
      (delete-file first)
      (delete-file second))))

(ert-deftest vulpea-db-worker-fallback-retries-locked-database ()
  "A fallback that finds the database locked tries again.
In full-write mode the worker commits through its own connection, and
a synchronous write from the session can meet that commit; giving up
would leave the file out of the database until its next change."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: locked-once\n:END:\n#+title: L\n"
    (vulpea-test--with-temp-db
      (vulpea-db)
      (let ((vulpea-db-worker--fallback-queue nil)
            (vulpea-db-worker--fallback-timer nil)
            (vulpea-db-worker--fallback-attempts (make-hash-table :test #'equal))
            (update (symbol-function 'vulpea-db-update-file))
            (attempts 0)
            statuses)
        (cl-letf (((symbol-function 'vulpea-db-update-file)
                   (lambda (p)
                     (setq attempts (1+ attempts))
                     (if (= attempts 1)
                         (signal 'sqlite-locked-error '("database is locked"))
                       (funcall update p)))))
          (let ((vulpea-db-worker-done-functions
                 (list (lambda (_p status _c) (push status statuses))))
                (inhibit-message t))
            (vulpea-db-worker--queue-fallback path)
            (vulpea-db-worker-test--drain-fallbacks)))
        (should (= attempts 2))
        (should (equal statuses '(applied)))
        (should (vulpea-db-get-by-id "locked-once"))))))

(ert-deftest vulpea-db-worker-fallback-retry-keeps-one-timer ()
  "A retry after a locked database never leaves two fallback timers.
The reply handler can queue another file while the locked one is
being parsed, which schedules a tick of its own; a second timer
would run the retries twice as fast and halve their time budget."
  (let* ((locked-path (vulpea-test--create-temp-org-file
                       ":PROPERTIES:\n:ID: locked-retry\n:END:\n#+title: L\n"))
         (other-path (vulpea-test--create-temp-org-file
                      ":PROPERTIES:\n:ID: queued-meanwhile\n:END:\n#+title: Q\n"))
         (fallback-timers
          (lambda ()
            (seq-count (lambda (timer)
                         (eq (timer--function timer)
                             #'vulpea-db-worker--run-fallback))
                       timer-list))))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (let ((vulpea-db-worker--fallback-queue nil)
                (vulpea-db-worker--fallback-timer nil)
                (vulpea-db-worker--fallback-attempts (make-hash-table :test #'equal))
                (before (funcall fallback-timers))
                (queued nil))
            (cl-letf (((symbol-function 'vulpea-db-update-file)
                       (lambda (p)
                         (when (and (equal p locked-path) (not queued))
                           (setq queued t)
                           (vulpea-db-worker--queue-fallback other-path))
                         (signal 'sqlite-locked-error '("database is locked")))))
              (let ((inhibit-message t))
                (vulpea-db-worker--queue-fallback locked-path)
                ;; Stand in for the tick queueing scheduled
                (cancel-timer vulpea-db-worker--fallback-timer)
                (vulpea-db-worker--run-fallback)))
            (should (<= (- (funcall fallback-timers) before) 1))
            (vulpea-db-worker-stop)
            (should (= before (funcall fallback-timers)))))
      (delete-file locked-path)
      (delete-file other-path))))

(ert-deftest vulpea-db-worker-salvage-survives-failed-respawn ()
  "Salvaged files are all indexed when the worker cannot respawn.
Without autosync, salvage asks the worker for each file again; when
the worker cannot start (its Emacs binary gone after an upgrade), the
spawn error must not stop the loop and lose the files after the
first.  They are indexed in the session instead."
  (let* ((paths (mapcar (lambda (i)
                          (vulpea-test--create-temp-org-file
                           (format ":PROPERTIES:\n:ID: salvaged-%d\n:END:\n#+title: S%d\n"
                                   i i)))
                        '(1 2)))
         (vulpea-db-autosync-mode nil)
         (invocation-directory "/nonexistent/vulpea-test-emacs/")
         (vulpea-db-worker--broken nil)
         (vulpea-db-worker--crash-times nil))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (cl-letf (((symbol-function 'display-warning) #'ignore))
            (let ((inhibit-message t))
              (vulpea-db-worker--salvage-requeue
               paths (make-hash-table :test #'equal))))
          (should (vulpea-db-get-by-id "salvaged-1"))
          (should (vulpea-db-get-by-id "salvaged-2")))
      (vulpea-db-worker-stop)
      (mapc #'delete-file paths))))

;;; Batched apply of worker results

(defmacro vulpea-db-worker-test--with-reply-state (&rest body)
  "Run BODY with fresh client state, fed replies by hand.
`vulpea-db-worker--process' is the symbol `fake-worker': pass it to
`vulpea-db-worker--filter' to feed protocol text as if the worker
printed it.  Results still waiting to be applied when BODY exits are
dropped."
  (declare (indent 0))
  `(let ((vulpea-db-worker--process 'fake-worker)
         (vulpea-db-worker--in-flight nil)
         (vulpea-db-worker--in-flight-tail nil)
         (vulpea-db-worker--in-flight-count 0)
         (vulpea-db-worker--output-pending nil)
         (vulpea-db-worker--current nil)
         (vulpea-db-worker--force (make-hash-table :test 'equal))
         (vulpea-db-worker--results nil)
         (vulpea-db-worker--results-tail nil)
         (vulpea-db-worker--results-count 0)
         (vulpea-db-worker--results-timer nil))
     (unwind-protect
         (progn ,@body)
       (when (timerp vulpea-db-worker--results-timer)
         (cancel-timer vulpea-db-worker--results-timer)))))

(defun vulpea-db-worker-test--wait-results (&optional seconds)
  "Wait up to SECONDS (default 10) until no result waits to be applied.
For tests feeding replies by hand, where there is no process to wait
on."
  (let ((deadline (+ (float-time) (or seconds 10))))
    (while (and vulpea-db-worker--results (< (float-time) deadline))
      (accept-process-output nil 0.01)))
  (should-not vulpea-db-worker--results))

(defun vulpea-db-worker-test--track (paths)
  "Record PATHS as in flight, as `vulpea-db-worker-request' would."
  (setq vulpea-db-worker--in-flight (copy-sequence paths)
        vulpea-db-worker--in-flight-tail (last vulpea-db-worker--in-flight)
        vulpea-db-worker--in-flight-count (length paths)))

(defun vulpea-db-worker-test--replies (paths)
  "Return the protocol text the worker prints for PATHS.
The worker side runs in this process, with this session's settings."
  (with-output-to-string
    (dolist (path paths)
      (vulpea-db-worker--handle-parse path))))

(defun vulpea-db-worker-test--write (dir name content)
  "Write CONTENT to NAME in DIR and return the file's path."
  (let ((path (expand-file-name name dir)))
    (with-temp-file path
      (insert content))
    path))

(defun vulpea-db-worker-test--batch-files (dir)
  "Write a small set of related notes to DIR; return their paths.
Covers the adversarial corpus, links between files and an id two
files contain (the second insert loses and records a pending claim),
so the order files are written in matters."
  (list
   (vulpea-db-worker-test--write
    dir "corpus.org" vulpea-db-extract-test--granularity-corpus)
   (vulpea-db-worker-test--write
    dir "a.org"
    (concat ":PROPERTIES:\n:ID: batch-a\n:END:\n#+title: A\n#+filetags: :fa:\n\n"
            "Links to [[id:batch-b][B]].\n\n"
            "* Shared\n:PROPERTIES:\n:ID: batch-shared\n:END:\n"
            "* Task :ta:\n:PROPERTIES:\n:ID: batch-task\n:END:\n"
            "- key :: value\n"))
   (vulpea-db-worker-test--write
    dir "b.org"
    (concat ":PROPERTIES:\n:ID: batch-b\n:END:\n#+title: B\n\n"
            "Back to [[id:batch-a][A]].\n\n"
            "* Shared copy\n:PROPERTIES:\n:ID: batch-shared\n:END:\n"))))

(defun vulpea-db-worker-test--claims ()
  "Return the pending claims of the current database, ordered."
  (emacsql (vulpea-db) [:select [id path] :from pending-claims
                        :order-by [(asc id) (asc path)]]))

(defun vulpea-db-worker-test--committed-notes (path)
  "Count the committed notes of PATH, read through a second connection.
A second connection sees only what was committed, never the rows of
a transaction still open on the main one."
  (let ((db (emacsql-sqlite-builtin vulpea-db-location)))
    (unwind-protect
        (caar (emacsql db [:select (funcall count *) :from notes
                           :where (= path $s1)]
                       (vulpea-db-normalize-path path)))
      (emacsql-close db))))

(defmacro vulpea-db-worker-test--counting-transactions (var &rest body)
  "Run BODY, counting the write transactions it opens in VAR."
  (declare (indent 1))
  `(cl-letf* ((orig (symbol-function 'sqlite-execute))
              ((symbol-function 'sqlite-execute)
               (lambda (db query &rest args)
                 (when (equal query "BEGIN IMMEDIATE")
                   (setq ,var (1+ ,var)))
                 (apply orig db query args))))
     ,@body))

(ert-deftest vulpea-db-worker-batched-replies-equal-sync ()
  "Replies arriving together are applied in one transaction.
The database ends up exactly as indexing the same files synchronously
one by one leaves it, pending claims included.  Each file is still
announced once, after the commit: a handler reading the database
through another connection already sees its notes.  The data-changed
announcement of a file comes before its worker completion, as it does
when results are applied one at a time."
  (let* ((dir (make-temp-file "vulpea-batch-" t))
         (paths (vulpea-db-worker-test--batch-files dir))
         (vulpea-db-index-heading-level t)
         sync-dump sync-claims sync-counts batch-dump batch-claims)
    (unwind-protect
        (progn
          (vulpea-test--with-temp-db
            (vulpea-db)
            (setq sync-counts (mapcar #'vulpea-db-update-file paths))
            (setq sync-dump (vulpea-db-worker-test--db-dump)
                  sync-claims (vulpea-db-worker-test--claims)))
          (should (equal (vulpea-db-worker-test--claims-paths sync-claims)
                         (list (vulpea-db-normalize-path (nth 2 paths)))))
          (vulpea-test--with-temp-db
            (vulpea-db)
            (let ((replies (vulpea-db-worker-test--replies paths))
                  (transactions 0)
                  events)
              (vulpea-db-worker-test--with-reply-state
                (vulpea-db-worker-test--track paths)
                (let ((vulpea-db-updated-functions
                       (list (lambda (p count)
                               (push (list 'updated p count
                                           emacsql--transaction-level
                                           (vulpea-db-worker-test--committed-notes p))
                                     events))))
                      (vulpea-db-worker-done-functions
                       (list (lambda (p status count)
                               (push (list 'done p status count) events)))))
                  (vulpea-db-worker-test--counting-transactions transactions
                    (vulpea-db-worker--filter 'fake-worker replies))))
              (should (= transactions 1))
              ;; Each handler already saw the file's rows committed
              (should (equal (nreverse events)
                             (cl-mapcan
                              (lambda (p count)
                                (list (list 'updated p count 0
                                            (vulpea-db-worker-test--committed-notes p))
                                      (list 'done p 'applied count)))
                              paths sync-counts)))
              (setq batch-dump (vulpea-db-worker-test--db-dump)
                    batch-claims (vulpea-db-worker-test--claims))))
          (should (equal sync-claims batch-claims))
          (should (equal (plist-get sync-dump :files)
                         (plist-get batch-dump :files)))
          (dolist (table '(:notes :tags :links :meta :properties))
            (should (equal (plist-get sync-dump table)
                           (plist-get batch-dump table)))))
      (delete-directory dir t))))

(defun vulpea-db-worker-test--claims-paths (claims)
  "Return the distinct paths of CLAIMS, rows of id and path."
  (seq-uniq (mapcar #'cadr claims)))

(ert-deftest vulpea-db-worker-batched-stale-result-requeued-alone ()
  "A stale result inside a batch is discarded without costing the rest.
The file changed after the worker read it: its result is dropped and
the file re-enqueued, while the files around it land in the same
transaction."
  (let* ((dir (make-temp-file "vulpea-batch-stale-" t))
         (a (vulpea-db-worker-test--write
             dir "a.org" ":PROPERTIES:\n:ID: stale-batch-a\n:END:\n#+title: A\n"))
         (b (vulpea-db-worker-test--write
             dir "b.org" ":PROPERTIES:\n:ID: stale-batch-b\n:END:\n#+title: B\n"))
         (c (vulpea-db-worker-test--write
             dir "c.org" ":PROPERTIES:\n:ID: stale-batch-c\n:END:\n#+title: C\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (let ((replies (vulpea-db-worker-test--replies (list a b c)))
                (transactions 0)
                statuses requeued)
            ;; B changes after the worker read it
            (vulpea-db-worker-test--write
             dir "b.org" ":PROPERTIES:\n:ID: stale-batch-b\n:END:\n#+title: B, longer now\n")
            (vulpea-db-worker-test--with-reply-state
              (vulpea-db-worker-test--track (list a b c))
              (puthash b t vulpea-db-worker--force)
              (cl-letf (((symbol-function 'vulpea-db-worker--reenqueue)
                         (lambda (path &optional force)
                           (push (list path force) requeued))))
                (let ((vulpea-db-worker-done-functions
                       (list (lambda (p status _count)
                               (push (cons p status) statuses)))))
                  (vulpea-db-worker-test--counting-transactions transactions
                    (vulpea-db-worker--filter 'fake-worker replies)))))
            (should (= transactions 1))
            (should (equal (nreverse statuses)
                           (list (cons a 'applied) (cons b 'stale) (cons c 'applied))))
            ;; The force flag travels with the retry
            (should (equal requeued (list (list b t))))
            (should (vulpea-db-get-by-id "stale-batch-a"))
            (should-not (vulpea-db-get-by-id "stale-batch-b"))
            (should-not (vulpea-db--get-file-hash b))
            (should (vulpea-db-get-by-id "stale-batch-c"))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-batched-apply-error-spares-the-rest ()
  "A file whose apply fails inside a batch does not cost the others.
Its writes are undone - the notes it had before stay as they were -
it is reported as `error' and never announced, and the other files
of the batch are applied and announced as usual."
  (let* ((dir (make-temp-file "vulpea-batch-error-" t))
         (a (vulpea-db-worker-test--write
             dir "a.org" ":PROPERTIES:\n:ID: error-batch-a\n:END:\n#+title: A\n"))
         (b (vulpea-db-worker-test--write
             dir "b.org" ":PROPERTIES:\n:ID: error-batch-b\n:END:\n#+title: B old\n"))
         (c (vulpea-db-worker-test--write
             dir "c.org" ":PROPERTIES:\n:ID: error-batch-c\n:END:\n#+title: C\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (vulpea-db-update-file b)
          (let ((old-hash (vulpea-db--get-file-hash b)))
            (vulpea-db-worker-test--write
             dir "b.org"
             (concat ":PROPERTIES:\n:ID: error-batch-b\n:END:\n#+title: B new\n\n"
                     "* Heading\n:PROPERTIES:\n:ID: error-batch-b-heading\n:END:\n"))
            (let ((replies (vulpea-db-worker-test--replies (list a b c)))
                  (transactions 0)
                  (vulpea-db--extractors
                   (list (make-vulpea-extractor
                          :name 'boom
                          :requires-ast nil
                          :extract-fn (lambda (_ctx data)
                                        (when (equal (plist-get data :id)
                                                     "error-batch-b-heading")
                                          (error "Boom"))
                                        data))))
                  statuses updated)
              (vulpea-db-worker-test--with-reply-state
                (vulpea-db-worker-test--track (list a b c))
                (let ((vulpea-db-worker-done-functions
                       (list (lambda (p status _count)
                               (push (cons p status) statuses))))
                      (vulpea-db-updated-functions
                       (list (lambda (p _count) (push p updated))))
                      (inhibit-message t))
                  (vulpea-db-worker-test--counting-transactions transactions
                    (vulpea-db-worker--filter 'fake-worker replies))))
              (should (= transactions 1))
              (should (equal (nreverse statuses)
                             (list (cons a 'applied) (cons b 'error) (cons c 'applied))))
              (should (equal (nreverse updated) (list a c)))
              (should (vulpea-db-get-by-id "error-batch-a"))
              (should (vulpea-db-get-by-id "error-batch-c"))
              ;; B is exactly as before the failed apply
              (should (equal (vulpea-note-title (vulpea-db-get-by-id "error-batch-b"))
                             "B old"))
              (should-not (vulpea-db-get-by-id "error-batch-b-heading"))
              (should (equal (vulpea-db--get-file-hash b) old-hash)))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-batched-commit-failure-applies-one-by-one ()
  "A batch that fails to commit is applied again file by file.
A commit can fail - another connection holding a read lock past the
busy timeout - and rolls everything back; each file then gets the
transaction of its own it would have had without batching."
  (let* ((dir (make-temp-file "vulpea-batch-commit-" t))
         (paths (list
                 (vulpea-db-worker-test--write
                  dir "a.org" ":PROPERTIES:\n:ID: commit-a\n:END:\n#+title: A\n")
                 (vulpea-db-worker-test--write
                  dir "b.org" ":PROPERTIES:\n:ID: commit-b\n:END:\n#+title: B\n"))))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (let ((replies (vulpea-db-worker-test--replies paths))
                (transactions 0)
                (failed nil)
                statuses updated)
            (vulpea-db-worker-test--with-reply-state
              (vulpea-db-worker-test--track paths)
              (let ((vulpea-db-worker-done-functions
                     (list (lambda (p status _count)
                             (push (cons p status) statuses))))
                    (vulpea-db-updated-functions
                     (list (lambda (p _count) (push p updated))))
                    (inhibit-message t))
                (vulpea-db-worker-test--counting-transactions transactions
                  (cl-letf* ((orig (symbol-function 'sqlite-execute))
                             ((symbol-function 'sqlite-execute)
                              (lambda (db query &rest args)
                                (if (and (equal query "COMMIT") (not failed))
                                    (progn
                                      (setq failed t)
                                      (signal 'sqlite-locked-error
                                              '("database is locked")))
                                  (apply orig db query args)))))
                    (vulpea-db-worker--filter 'fake-worker replies)))))
            (should failed)
            (should (= transactions 3))
            (should (equal (nreverse statuses)
                           (mapcar (lambda (p) (cons p 'applied)) paths)))
            (should (equal (nreverse updated) paths))
            (should (vulpea-db-get-by-id "commit-a"))
            (should (vulpea-db-get-by-id "commit-b"))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-batched-apply-yields-past-budget ()
  "A batch stops at its time budget and the rest follows from a timer.
So the main thread is never blocked for a whole backlog at once.
Every file still lands, and the worker counts as busy until it has."
  (let* ((dir (make-temp-file "vulpea-batch-budget-" t))
         (paths (mapcar (lambda (i)
                          (vulpea-db-worker-test--write
                           dir (format "%d.org" i)
                           (format ":PROPERTIES:\n:ID: budget-%d\n:END:\n#+title: N%d\n"
                                   i i)))
                        '(1 2 3))))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (let ((replies (vulpea-db-worker-test--replies paths))
                (transactions 0)
                (vulpea-db-worker--results-budget 0))
            (vulpea-db-worker-test--with-reply-state
              (vulpea-db-worker-test--track paths)
              (vulpea-db-worker-test--counting-transactions transactions
                (vulpea-db-worker--filter 'fake-worker replies)
                ;; One file per transaction with no budget to spare
                (should (= transactions 1))
                (should (vulpea-db-get-by-id "budget-1"))
                (should-not (vulpea-db-get-by-id "budget-2"))
                (should (vulpea-db-worker-busy-p))
                (vulpea-db-worker-test--wait-results)))
            (should (= transactions 3))
            (dolist (i '(1 2 3))
              (should (vulpea-db-get-by-id (format "budget-%d" i))))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-results-wait-for-more-while-in-flight ()
  "A result waits briefly while more are in flight, then lands.
Waiting is what makes batches: the replies of a bulk sync arrive a
few at a time.  The worker counts as busy while a result waits, even
once nothing is in flight."
  (let* ((dir (make-temp-file "vulpea-batch-wait-" t))
         (a (vulpea-db-worker-test--write
             dir "a.org" ":PROPERTIES:\n:ID: wait-a\n:END:\n#+title: A\n"))
         (b (vulpea-db-worker-test--write
             dir "b.org" ":PROPERTIES:\n:ID: wait-b\n:END:\n#+title: B\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (vulpea-db-worker-test--with-reply-state
            (vulpea-db-worker-test--track (list a b))
            (vulpea-db-worker--filter 'fake-worker
                                      (vulpea-db-worker-test--replies (list a)))
            (should-not (vulpea-db-get-by-id "wait-a"))
            ;; B's request is gone without a result (as after a stop
            ;; of its own); A's result still has to land
            (vulpea-db-worker--forget b)
            (should (vulpea-db-worker-busy-p))
            (vulpea-db-worker-test--wait-results)
            (should (vulpea-db-get-by-id "wait-a"))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-waiting-results-fill-the-window ()
  "A window's worth of results waiting to be applied stops new requests.
A main thread applying more slowly than the worker parses must slow
the requests down instead of piling up parsed results.  A few results
waiting, the normal case, take no room."
  (let* ((dir (make-temp-file "vulpea-batch-window-" t))
         (paths (mapcar (lambda (i)
                          (vulpea-db-worker-test--write
                           dir (format "%d.org" i)
                           (format ":PROPERTIES:\n:ID: window-%d\n:END:\n" i)))
                        '(1 2 3)))
         (vulpea-db-worker-max-in-flight 2))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (vulpea-db-worker-test--with-reply-state
            ;; One more request than the replies, so results wait
            (vulpea-db-worker-test--track paths)
            (vulpea-db-worker--filter
             'fake-worker (vulpea-db-worker-test--replies (list (car paths))))
            (should (= vulpea-db-worker--results-count 1))
            (should (= (vulpea-db-worker-free-slots) 0))
            (vulpea-db-worker--filter
             'fake-worker (vulpea-db-worker-test--replies (list (cadr paths))))
            ;; One request in flight, two results waiting: full
            (should (= vulpea-db-worker--results-count 2))
            (should (vulpea-db-worker-saturated-p))
            (should (= (vulpea-db-worker-free-slots) 0))
            (vulpea-db-worker--forget (nth 2 paths))
            (vulpea-db-worker-test--wait-results)
            (should (= vulpea-db-worker--results-count 0))
            (should (= (vulpea-db-worker-free-slots) 2))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-results-not-applied-inside-open-transaction ()
  "Results reaching the filter during a transaction wait for it to end.
A filter runs whenever Emacs waits, and code holding a transaction
can wait (a passphrase prompt while parsing an encrypted file).
Applying there would announce files before their data is committed,
and a rollback of that transaction would take them along."
  (let* ((dir (make-temp-file "vulpea-batch-nested-" t))
         (a (vulpea-db-worker-test--write
             dir "a.org" ":PROPERTIES:\n:ID: nested-a\n:END:\n#+title: A\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (let ((replies (vulpea-db-worker-test--replies (list a)))
                updated)
            (vulpea-db-worker-test--with-reply-state
              (vulpea-db-worker-test--track (list a))
              (let ((vulpea-db-updated-functions
                     (list (lambda (p _count) (push p updated)))))
                (vulpea-db--with-transaction (vulpea-db)
                  (vulpea-db-worker--filter 'fake-worker replies)
                  (should-not updated))
                (vulpea-db-worker-test--wait-results)
                (should (equal updated (list a)))))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-stop-drops-waiting-results ()
  "Stopping the worker drops results not applied yet.
Like in-flight requests: an explicit stop means the caller does not
want the work back, and a timer applying them later could write into
whatever database is current by then."
  (let* ((dir (make-temp-file "vulpea-batch-stop-" t))
         (a (vulpea-db-worker-test--write
             dir "a.org" ":PROPERTIES:\n:ID: stop-a\n:END:\n#+title: A\n"))
         (b (vulpea-db-worker-test--write
             dir "b.org" ":PROPERTIES:\n:ID: stop-b\n:END:\n#+title: B\n")))
    (unwind-protect
        (vulpea-test--with-temp-db
          (vulpea-db)
          (vulpea-db-worker-test--with-reply-state
            (vulpea-db-worker-test--track (list a b))
            (vulpea-db-worker--filter 'fake-worker
                                      (vulpea-db-worker-test--replies (list a)))
            (vulpea-db-worker-stop)
            (should-not (vulpea-db-worker-busy-p))
            (should-not vulpea-db-worker--results)
            (sit-for 0.2)
            (should-not (vulpea-db-get-by-id "stop-a"))))
      (delete-directory dir t))))

(ert-deftest vulpea-db-worker-async-database-equals-sync-many-files ()
  "Many files sent to the worker at once land as indexing them one by one.
Their results arrive close together and are applied in batches; the
database must not tell."
  (let* ((dir (make-temp-file "vulpea-worker-many-" t))
         (paths (append
                 (vulpea-db-worker-test--batch-files dir)
                 (mapcar (lambda (i)
                           (vulpea-db-worker-test--write
                            dir (format "n%d.org" i)
                            (format (concat ":PROPERTIES:\n:ID: many-%d\n:END:\n"
                                            "#+title: Note %d\n\n"
                                            "See [[id:many-%d][next]].\n\n"
                                            "* Heading %d\n:PROPERTIES:\n"
                                            ":ID: many-h-%d\n:END:\n")
                                    i i (1+ i) i i)))
                         (number-sequence 1 30))))
         (vulpea-db-index-heading-level t)
         (vulpea-db-worker--broken nil)
         (vulpea-db-worker--crash-times nil)
         sync-dump async-dump sync-claims async-claims)
    (unwind-protect
        (progn
          (vulpea-test--with-temp-db
            (vulpea-db)
            (mapc #'vulpea-db-update-file paths)
            (setq sync-dump (vulpea-db-worker-test--db-dump)
                  sync-claims (vulpea-db-worker-test--claims)))
          (vulpea-test--with-temp-db
            (vulpea-db)
            (dolist (path paths)
              (vulpea-db-worker-request path))
            (vulpea-db-worker-test--wait)
            (setq async-dump (vulpea-db-worker-test--db-dump)
                  async-claims (vulpea-db-worker-test--claims)))
          (should (equal sync-claims async-claims))
          (should (equal (plist-get sync-dump :files)
                         (plist-get async-dump :files)))
          (dolist (table '(:notes :tags :links :meta :properties))
            (should (equal (plist-get sync-dump table)
                           (plist-get async-dump table)))))
      (vulpea-db-worker-stop)
      (delete-directory dir t))))

;;; Session vs worker comparison

(ert-deftest vulpea-db-worker-compare-files-sees-heading-only-drift ()
  "A difference only a heading carries is still reported.
With tag inheritance turned off by a session-only hook, the file
note keeps its own tags and only the heading's inherited ones move."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: head-file\n:END:\n#+title: F\n#+filetags: :ftag:\n\n* H\n:PROPERTIES:\n:ID: head-h\n:END:\n"
    (let ((vulpea-db-parse-method 'temp-buffer)
          (org-use-tag-inheritance t)
          (org-mode-hook
           (list (lambda () (setq-local org-use-tag-inheritance nil)))))
      (let ((result (vulpea-db-worker-compare-files (list path))))
        (should (equal (mapcar #'car result) (list path)))
        (should (equal (cdar result) '(:tags)))))))

(ert-deftest vulpea-db-worker-compare-files-sees-heading-count-drift ()
  "A different number of heading notes is reported as :headings."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: count-file\n:END:\n#+title: F\n\n* H\n:PROPERTIES:\n:ID: count-h\n:END:\n"
    (let ((vulpea-db-parse-method 'temp-buffer)
          (vulpea-db-index-heading-level t)
          (org-mode-hook
           (list (lambda () (setq-local vulpea-db-index-heading-level nil)))))
      (let ((result (vulpea-db-worker-compare-files (list path))))
        (should (equal (mapcar #'car result) (list path)))
        (should (memq :headings (cdar result)))))))

(ert-deftest vulpea-db-worker-compare-files-agrees-by-default ()
  "With nothing configured differently, worker and session agree."
  (vulpea-db-worker-test--with-file
      vulpea-db-extract-test--granularity-corpus
    (let ((vulpea-db-parse-method 'temp-buffer)
          (org-mode-hook nil))
      (should (equal (vulpea-db-worker-compare-files (list path))
                     nil)))))

(ert-deftest vulpea-db-worker-compare-files-names-differing-fields ()
  "A session-only setting shows up as the fields it changes.
Here a mode hook the worker never runs sets the category, so every
note's category (and where it came from) differs."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: cmp-file\n:END:\n#+title: F\n\n* H\n:PROPERTIES:\n:ID: cmp-h\n:END:\n"
    (let ((vulpea-db-parse-method 'temp-buffer)
          (org-mode-hook
           (list (lambda () (setq-local org-category "from-hook")))))
      (let ((result (vulpea-db-worker-compare-files (list path))))
        (should (equal (mapcar #'car result) (list path)))
        (should (memq :category (cdar result)))))))

(ert-deftest vulpea-db-worker-compare-files-accepts-handed-back-files ()
  "A file the worker hands back is not a difference.
It is indexed in the session, so session and database agree."
  (let ((org-link-abbrev-alist '(("fn" . vulpea-db-worker-test--abbrev-fn))))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: handed-back\n:END:\n#+title: H\n\n[[fn:target]]\n"
      (let ((vulpea-db-parse-method 'temp-buffer)
            (org-mode-hook nil))
        (should (equal (vulpea-db-worker-compare-files (list path)) nil))))))

(ert-deftest vulpea-db-worker-compare-files-accepts-fallback-files ()
  "A file the worker fails on is not a difference either.
The live path indexes it in the session, so session and database
agree; the comparison counts it among the files the session indexes."
  (vulpea-db-worker-test--with-file
      ":PROPERTIES:\n:ID: falls-back\n:END:\n#+title: F\n"
    (cl-letf (((symbol-function 'vulpea-db-worker--parse-in-fresh-worker)
               (lambda (paths)
                 (let ((results (make-hash-table :test #'equal)))
                   (dolist (p paths) (puthash p "Lisp nesting exceeds" results))
                   results))))
      (should (equal (vulpea-db-worker-compare-files (list path)) nil))
      (should (= 1 vulpea-db-worker--compare-session-indexed)))))

(ert-deftest vulpea-db-worker-compare-files-reports-errors ()
  "A file that cannot be compared is reported, not fatal."
  (let ((missing (expand-file-name "vulpea-no-such-file.org"
                                   temporary-file-directory)))
    (let ((result (vulpea-db-worker-compare-files (list missing))))
      (should (equal (mapcar #'car result) (list missing)))
      (should (stringp (cdar result))))))

;;; Prestart

(defmacro vulpea-db-worker-test--with-autosync (&rest body)
  "Run BODY with autosync enabled on a temp database.
No directories, watchers or startup scan: the only thing enabling the
mode can start is the worker.  Disables the mode afterwards."
  (declare (indent 0))
  `(vulpea-test--with-temp-db
     (vulpea-db)
     (let ((vulpea-db-sync-directories nil)
           (vulpea-db-sync-external-method nil)
           (vulpea-db-sync-scan-on-enable nil)
           (vulpea-db-sync-verbose nil)
           (vulpea-db-worker--broken nil)
           (vulpea-db-worker--crash-times nil))
       (unwind-protect
           (progn
             (vulpea-db-autosync-mode 1)
             ,@body)
         (vulpea-db-autosync-mode -1)))))

(defmacro vulpea-db-worker-test--counting-spawns (var &rest body)
  "Run BODY counting worker spawns in VAR."
  (declare (indent 1))
  (let ((orig (make-symbol "orig")))
    `(let ((,orig (symbol-function 'make-process)))
       (cl-letf (((symbol-function 'make-process)
                  (lambda (&rest args)
                    (when (equal (plist-get args :name) "vulpea-worker")
                      (setq ,var (1+ ,var)))
                    (apply ,orig args))))
         ,@body))))

(ert-deftest vulpea-db-worker-prestart-after-autosync ()
  "Enabling autosync starts the worker in idle time, before any change."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-worker-prestart t))
    (vulpea-db-worker-test--with-autosync
      ;; Enabling the mode itself spawns nothing
      (should-not (process-live-p vulpea-db-worker--process))
      (let ((timer vulpea-db-worker--prestart-timer))
        (should (memq timer timer-idle-list))
        (timer-event-handler timer))
      (should (process-live-p vulpea-db-worker--process))
      (should-not vulpea-db-worker--prestart-timer))
    (should-not (process-live-p vulpea-db-worker--process))))

(ert-deftest vulpea-db-worker-prestarted-worker-serves-first-request ()
  "The first request after a prestart goes to the running worker."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-worker-prestart t)
        (spawns 0))
    (vulpea-db-worker-test--with-file
        ":PROPERTIES:\n:ID: prestarted\n:END:\n#+title: P\n"
      (vulpea-db-worker-test--with-autosync
        (vulpea-db-worker-test--counting-spawns spawns
          (timer-event-handler vulpea-db-worker--prestart-timer)
          (vulpea-db-worker-request path)
          (vulpea-db-worker-test--wait))
        (should (= spawns 1))
        (should (vulpea-db-get-by-id "prestarted"))))))

(ert-deftest vulpea-db-worker-no-prestart-when-async-off ()
  "Without async extraction, enabling autosync starts no worker."
  (let ((vulpea-db-async-extraction nil)
        (vulpea-db-worker-prestart t))
    (vulpea-db-worker-test--with-autosync
      (should-not vulpea-db-worker--prestart-timer)
      (should-not (process-live-p vulpea-db-worker--process)))))

(ert-deftest vulpea-db-worker-no-prestart-when-opted-out ()
  "With `vulpea-db-worker-prestart' nil the worker spawns on demand."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-worker-prestart nil))
    (vulpea-db-worker-test--with-autosync
      (should-not vulpea-db-worker--prestart-timer)
      (should-not (process-live-p vulpea-db-worker--process)))))

(ert-deftest vulpea-db-worker-prestart-after-request-no-double-spawn ()
  "A request that beats the idle start keeps its worker."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-worker-prestart t)
        (spawns 0))
    (vulpea-db-worker-test--with-autosync
      (let ((timer vulpea-db-worker--prestart-timer))
        (vulpea-db-worker-test--counting-spawns spawns
          (vulpea-db-worker--ensure)
          (let ((proc vulpea-db-worker--process))
            ;; The spawn withdrew the pending start...
            (should-not (memq timer timer-idle-list))
            ;; ...and a start that fires anyway leaves the worker be
            (timer-event-handler timer)
            (should (eq proc vulpea-db-worker--process))
            (should (process-live-p proc))))
        (should (= spawns 1))))))

(ert-deftest vulpea-db-worker-prestart-cancelled-by-stop ()
  "Disabling autosync before the idle start cancels it."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-worker-prestart t))
    (vulpea-db-worker-test--with-autosync
      (let ((timer vulpea-db-worker--prestart-timer))
        (should (timerp timer))
        (vulpea-db-autosync-mode -1)
        (should-not (memq timer timer-idle-list))
        (should-not vulpea-db-worker--prestart-timer)
        (should-not (process-live-p vulpea-db-worker--process))))))

(ert-deftest vulpea-db-worker-prestart-skips-rejecting-worker ()
  "No worker starts ahead of time when it would refuse .org files.
The reasons are checked when the timer fires: init code may register
an extractor or break the worker after enabling the mode."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-worker-prestart t))
    (dolist (setup (list (lambda () (setq vulpea-db-worker--broken t))
                         (lambda () (setq vulpea-db-index-heading-level
                                          (lambda (_) t)))))
      (let ((vulpea-db-index-heading-level t))
        (vulpea-db-worker-test--with-autosync
          (let ((timer vulpea-db-worker--prestart-timer))
            (should (timerp timer))
            (funcall setup)
            (timer-event-handler timer)
            (should-not (process-live-p vulpea-db-worker--process))))))))

(ert-deftest vulpea-db-worker-diagnose-schedules-prestart ()
  "Diagnosis stops the worker; under autosync it starts again when idle."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-worker-prestart t))
    (vulpea-db-worker-test--with-autosync
      (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
        (vulpea-db-worker-diagnose))
      (should-not (process-live-p vulpea-db-worker--process))
      (should (memq vulpea-db-worker--prestart-timer timer-idle-list)))))

(ert-deftest vulpea-db-worker-pending-salvage-counts-as-busy ()
  "Files of a dead worker waiting to go back to the queue are unfinished.
Salvage hands them back on a timer.  Until it fires, a diagnosis must
refuse to run: it watches the worker's completions, so the requeue
would be reported to it instead of the sync queue."
  (let ((vulpea-db-worker--process nil)
        (vulpea-db-worker--in-flight (list "/tmp/vulpea-salvaged.org"))
        (vulpea-db-worker--in-flight-tail nil)
        (vulpea-db-worker--in-flight-count 1)
        (vulpea-db-worker--salvage-pending 0)
        (vulpea-db-worker-done-functions nil)
        (requeued nil))
    (setq vulpea-db-worker--in-flight-tail vulpea-db-worker--in-flight)
    (cl-letf (((symbol-function 'vulpea-db-worker--reenqueue)
               (lambda (path &optional _force) (push path requeued)))
              ((symbol-function 'message) #'ignore))
      (vulpea-db-worker--salvage)
      (should-not vulpea-db-worker--in-flight)
      (should (vulpea-db-worker-busy-p))
      (should-error (vulpea-db-worker-diagnose) :type 'user-error)
      (sit-for 0.05)
      (should (equal requeued '("/tmp/vulpea-salvaged.org")))
      (should-not (vulpea-db-worker-busy-p)))))

(ert-deftest vulpea-db-worker-diagnose-leaves-queued-files-to-the-queue ()
  "A file queued during a diagnosis is indexed once it is over.
The diagnosis waits on its worker for a reply, and the sync queue's
timer runs during that wait.  A file the queue sent to that worker
completed out of the queue's sight (the diagnosis watches the
completions) or was discarded when the diagnosis stopped the worker:
never indexed, and counted in flight for good, so the queue's
completion summaries never came again."
  (let ((vulpea-db-async-extraction t)
        (vulpea-db-async-extraction-threshold nil)
        (vulpea-db-worker-prestart nil))
    (vulpea-db-worker-test--with-autosync
      (let* ((dir (make-temp-file "vulpea-diagnose-queue-" t))
             (path (expand-file-name "queued.org" dir))
             (vulpea-db-sync-directories (list dir)))
        (unwind-protect
            (progn
              (with-temp-file path
                (insert ":PROPERTIES:\n:ID: diagnose-queued\n:END:\n#+title: Queued\n"))
              (vulpea-db-sync--enqueue path)
              (cl-letf (((symbol-function 'pop-to-buffer) #'ignore))
                (vulpea-db-worker-diagnose))
              ;; The queue sends the file now, to a new worker, and the
              ;; reply lands (as long as `vulpea-db-worker-test--wait')
              (let ((deadline (+ (float-time) 60)))
                (while (and (or vulpea-db-sync--queue
                                (> vulpea-db-sync--async-dispatched 0)
                                (vulpea-db-worker-busy-p))
                            (< (float-time) deadline))
                  (accept-process-output vulpea-db-worker--process 0.05)))
              (should (zerop vulpea-db-sync--async-dispatched))
              (should (vulpea-db-get-by-id "diagnose-queued")))
          (delete-directory dir t))))))

(provide 'vulpea-db-worker-test)
;;; vulpea-db-worker-test.el ends here
