;;; user-guide-examples-test.el --- Executable examples from the user guide -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2020-2026 Boris Buliga
;;
;; Author: Boris Buliga <boris@d12frosted.io>
;; Maintainer: Boris Buliga <boris@d12frosted.io>
;;
;; Created: 01 Dec 2026
;;
;; URL: https://github.com/d12frosted/vulpea
;;
;; License: GPLv3
;;
;; This file is not part of GNU Emacs.
;;
;;; Commentary:
;;
;; Recipes from docs/user-guide.org, read from the guide itself and run
;; against a real database, so the guide cannot drift from what works.
;;
;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'org)
(require 'org-id)
(require 'org-macs)
(require 'seq)
(require 'vulpea-test-helpers)
(require 'vulpea)

(defvar my-vulpea-note-types)
(defvar my-vulpea-template-directory)

(defconst vulpea-user-guide-test--file
  (expand-file-name "docs/user-guide.org"
                    (locate-dominating-file
                     (or load-file-name buffer-file-name default-directory)
                     "docs"))
  "Path to the user guide.")

(defun vulpea-user-guide-test--forms (heading)
  "Return Emacs Lisp forms from the source blocks under HEADING."
  (with-temp-buffer
    (insert-file-contents vulpea-user-guide-test--file)
    (let ((org-mode-hook nil)
          (forms nil))
      (org-mode)
      (goto-char (or (org-find-exact-headline-in-buffer heading nil t)
                     (error "No heading %S in the user guide" heading)))
      (org-narrow-to-subtree)
      (org-element-map (org-element-parse-buffer) 'src-block
        (lambda (block)
          (when (equal (org-element-property :language block) "emacs-lisp")
            (with-temp-buffer
              (insert (org-element-property :value block))
              (goto-char (point-min))
              (condition-case nil
                  (while t (push (read (current-buffer)) forms))
                (end-of-file nil))))))
      (nreverse forms))))

(defun vulpea-user-guide-test--pick (keys title fn)
  "Call FN with TITLE typed in selection and KEYS pressed in `org-mks'."
  (let ((keys (mapcar #'char-to-string keys)))
    (cl-letf (((symbol-function 'vulpea-select-from)
               (lambda (&rest _) (make-vulpea-note :title title :level 0)))
              ((symbol-function 'org--mks-read-key)
               (lambda (&rest _) (or (pop keys) (signal 'quit nil)))))
      (funcall fn :candidates-fn #'ignore))))

(defmacro vulpea-user-guide-test--with-note-types (&rest body)
  "Run BODY with the note types recipe from the guide set up."
  (declare (indent 0))
  `(vulpea-test--with-temp-db
     (vulpea-db)
     (let* ((root (file-truename (make-temp-file "vulpea-guide-" t)))
            (templates (expand-file-name "templates" root))
            (notes (expand-file-name "notes" root))
            (vulpea-default-notes-directory notes)
            (vulpea-create-default-function nil)
            (vulpea-create-default-template '(:file-name "${slug}.org"))
            (vulpea-find-default-create-fn nil)
            (vulpea-insert-default-note-fn nil)
            (vulpea-insert-default-create-fn nil)
            (vulpea-insert-handle-functions nil)
            (org-id-locations-file (expand-file-name "ids" root))
            (org-id-locations nil)
            (org-id-files nil)
            (visited nil))
       (unwind-protect
           (cl-letf (((symbol-function 'vulpea-visit)
                      (lambda (note &rest _) (setq visited note))))
             (make-directory templates)
             (make-directory notes)
             (with-temp-file (expand-file-name "interview.org" templates)
               (insert "* Questions for ${title}\n"))
             (dolist (form (vulpea-user-guide-test--forms
                            "Choosing a Note Type"))
               (eval form t))
             (setq my-vulpea-template-directory templates)
             ,@body)
         (delete-directory root t)))))

(ert-deftest vulpea-user-guide-note-types-find ()
  "Picking a type in `vulpea-find' creates the note from its spec."
  (vulpea-user-guide-test--with-note-types
    (vulpea-user-guide-test--pick "wi" "Jane Doe" #'vulpea-find)
    (should (equal (vulpea-note-title visited) "Interview of Jane Doe"))
    (should (string-match-p "/work/[0-9]+-interview_of_jane_doe\\.org\\'"
                            (vulpea-note-path visited)))
    (with-temp-buffer
      (insert-file-contents (vulpea-note-path visited))
      (should (string-match-p "^\\* Questions for Interview of Jane Doe$"
                              (buffer-string))))
    (vulpea-user-guide-test--pick "wp" "John" #'vulpea-find)
    (should (equal (vulpea-note-title visited) "John"))
    (should (equal (vulpea-note-tags visited) '("person")))
    (should (equal (vulpea-note-category visited) "person"))
    (vulpea-user-guide-test--pick "n" "Idea" #'vulpea-find)
    (should (string-match-p "/personal/[0-9]+-idea\\.org\\'"
                            (vulpea-note-path visited)))))

(ert-deftest vulpea-user-guide-note-types-insert ()
  "The same function serves `vulpea-insert'."
  (vulpea-user-guide-test--with-note-types
    (with-temp-buffer
      (org-mode)
      (vulpea-user-guide-test--pick "wp" "John" #'vulpea-insert)
      (should (string-match-p "\\`\\[\\[id:[^]]+\\]\\[John\\]\\]\\'"
                              (buffer-string))))))

(ert-deftest vulpea-user-guide-note-types-quit ()
  "Quitting the menu creates nothing."
  (vulpea-user-guide-test--with-note-types
    (should (eq 'quit
                (condition-case nil
                    (vulpea-user-guide-test--pick
                     "" "Nope" #'vulpea-find)
                  (quit 'quit))))
    (should-not visited)
    (should-not (directory-files-recursively notes "\\.org\\'"))))

(declare-function my-vulpea-note-visible-p "user-guide.org")

(ert-deftest vulpea-user-guide-hidden-notes ()
  "Hidden notes stay in the database but out of the cached candidates."
  (vulpea-test--with-temp-db-and-files
      '((:name "visible.org"
         :content ":PROPERTIES:
:ID: visible
:END:
#+title: Visible

Quoting [[id:fragment][the fragment]].
")
        (:name "mixed.org"
         :content ":PROPERTIES:
:ID: mixed
:END:
#+title: Mixed

* Fragment :hidden:
:PROPERTIES:
:ID: fragment
:END:
")
        (:name "hidden.org"
         :content ":PROPERTIES:
:ID: hidden-file
:END:
#+title: Hidden file
#+filetags: :hidden:

* Child
:PROPERTIES:
:ID: child
:END:
"))
    (let ((vulpea-select-cache t)
          (vulpea-select-cache-prewarm nil)
          (vulpea-select-dyncontext-fn nil)
          (vulpea-select-cache-default-filters nil)
          (vulpea-find-default-filter nil)
          (vulpea-insert-default-filter nil)
          (vulpea-find-default-candidates-source #'vulpea-db-query)
          (vulpea-insert-default-candidates-source #'vulpea-db-query))
      (vulpea-select-cache-drop)
      (unwind-protect
          (progn
            (dolist (form (vulpea-user-guide-test--forms
                           "Hiding Notes from Completion"))
              (eval form t))
            ;; served from the cache, not the uncached path
            (should (vulpea-select-cache-serves-p
                     nil nil vulpea-find-default-filter
                     vulpea-find-default-candidates-source t))
            (should (vulpea-select-cache-serves-p
                     nil nil vulpea-insert-default-filter
                     vulpea-insert-default-candidates-source t))
            ;; the tagged heading and everything under the filetag are out
            (should (equal
                     (sort (mapcar
                            (lambda (c) (get-text-property 0 'vulpea-note-id c))
                            (vulpea-select-cache-candidates
                             vulpea-find-default-filter))
                           #'string<)
                     '("mixed" "visible")))
            ;; but they are still notes, with their backlinks
            (should (vulpea-db-get-by-id "fragment"))
            (should (vulpea-db-get-by-id "child"))
            (should (equal (mapcar #'vulpea-note-id
                                   (vulpea-db-query-by-links-some
                                    '("fragment")))
                           '("visible"))))
        (vulpea-select-cache-drop)))))

(provide 'user-guide-examples-test)
;;; user-guide-examples-test.el ends here
