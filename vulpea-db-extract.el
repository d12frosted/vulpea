;;; vulpea-db-extract.el --- Parse and extract note data -*- lexical-binding: t; -*-
;;
;; Copyright (c) 2015-2026 Boris Buliga <boris@d12frosted.io>
;;
;; Author: Boris Buliga <boris@d12frosted.io>
;; Maintainer: Boris Buliga <boris@d12frosted.io>
;;
;; This program is free software; you can redistribute it and/or
;; modify it under the terms of the GNU General Public License as
;; published by the Free Software Foundation, either version 3 of the
;; License, or (at your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the GNU
;; General Public License for more details.
;;
;; You should have received a copy of the GNU General Public License
;; along with this program. If not, see
;; <http://www.gnu.org/licenses/>.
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
;; Parser and extractor system for Vulpea v2.
;;
;; This module provides:
;; - Parse-once architecture with org-element
;; - Parse context shared across extractors
;; - Core extractors (notes, tags, links, meta)
;; - Extractor registry for plugins
;; - Configurable heading-level indexing
;;
;; Design:
;; - Single org-element parse per file
;; - Parse context contains AST + file metadata
;; - Extractors are pure functions: context -> data
;; - Registry allows plugins to add custom extractors
;;
;;; Code:

(require 'org-element)
(require 'org-id)
(require 'seq)
(require 'cl-lib)
(require 'vulpea-db)
(require 'vulpea-note)
(require 'vulpea-buffer)

(declare-function org-attach-dir "org-attach"
                  (&optional create-if-not-exists-p no-fs-check))
(declare-function org-attach-dir-from-id "org-attach"
                  (id &optional existing))
(defvar org-attach-id-dir)
(defvar org-attach-id-to-path-function-list)
(declare-function vulpea-db-sync--enqueue "vulpea-db-sync"
                  (path &optional force no-count))

(defsubst vulpea-db--string-no-properties (value)
  "Return VALUE as a plain string without text properties."
  (when (and value (stringp value))
    (substring-no-properties value)))

(defun vulpea-db--strip-emphasis (str)
  "Strip Org emphasis markers from STR.

Removes emphasis markers for bold (*), italic (/), underline (_),
strikethrough (+), code (=), and verbatim (~).

Respects Org's emphasis rules: markers must be at word boundaries
and content must not start or end with whitespace.

Returns STR with emphasis markers removed, or nil if STR is nil."
  (when str
    (let ((result str))
      ;; Process each emphasis marker type
      ;; Pattern based on org-emph-re and org-verbatim-re structure:
      ;; - Pre: beginning of string OR space/punctuation
      ;; - Marker + non-whitespace content + same marker
      ;; - Post: end of string OR space/punctuation
      (dolist (marker '("\\*" "/" "_" "\\+" "=" "~"))
        (let ((re (concat
                   ;; Pre-marker context (group 1)
                   "\\(^\\|[-[:space:]('\"{]\\)"
                   ;; The emphasis: marker + content + marker (group 2 = full, group 3 = content)
                   marker
                   "\\([^[:space:]]\\|[^[:space:]][^" marker "]*[^[:space:]]\\)"
                   marker
                   ;; Post-marker context (group 4)
                   "\\([-[:space:].,:!?;'\")}\\[]\\|$\\)")))
          (while (string-match re result)
            (setq result (replace-match "\\1\\2\\3" nil nil result)))))
      result)))

(defun vulpea-db--strip-statistics-cookies (str)
  "Strip Org statistics cookies from STR.

Removes cookies of both forms - fraction ([3/5], [/]) and
percent ([50%], [%]) - wherever org itself updates one, glued to
a neighbouring word or not, closing the gap they leave behind.
Cookies reflect transient subtask state, not the heading's name,
so titles keep them out, same as they keep out the priority
cookie.  Other bracketed text is left intact.

A heading that is nothing but a cookie keeps it: a nameless note
is worse than a stale name.

Returns STR with cookies removed, or nil if STR is nil."
  (when str
    (let ((result str))
      (while (string-match
              "\\( ?\\)\\[[0-9]*\\(?:%\\|/[0-9]*\\)\\]\\( ?\\)"
              result)
        ;; A cookie between two words leaves the words apart.
        (setq result (replace-match
                      (if (and (string-empty-p (match-string 1 result))
                               (string-empty-p (match-string 2 result)))
                          ""
                        " ")
                      nil t result)))
      (let ((stripped (string-trim result)))
        (if (string-empty-p stripped) str stripped)))))

(defun vulpea-db--link-dest (type path)
  "Return the destination stored for a link of TYPE pointing at PATH.

An `id:' link is the only link that names a note, and Org may append a
search option to it after the id, as in \"UUID::*Sub heading\" (see
`vulpea-note--id-link-id').  The destination is then the id alone, or
no backlink query reaches the note.  Any other link keeps PATH as is:
a file name, for one, is not a note id."
  (if (equal type "id")
      (vulpea-note--id-link-id path)
    path))

(defun vulpea-db--extract-links-from-string (str &optional base-pos)
  "Extract org links from raw STR.

Returns list of plists with :dest, :type, :pos, and :description.
This is used for extracting links from keyword values like
#+TITLE or heading raw-values where org-element does not parse
links as elements.

BASE-POS is the buffer position of the start of STR.  Each
link's :pos is computed as BASE-POS + match offset within STR.
When BASE-POS is nil, the match offset within STR is used."
  (let ((result nil)
        (pos 0))
    (while (string-match org-link-bracket-re str pos)
      (let ((match-start (match-beginning 0))
            (description (match-string 2 str)))
        (setq pos (match-end 0))
        (let* ((raw-link (match-string 1 str))
               (type-and-path (if (string-match "\\`\\([^:]+\\):\\(.*\\)" raw-link)
                                  (cons (match-string 1 raw-link)
                                        (match-string 2 raw-link))
                                (cons "fuzzy" raw-link))))
          (push (list :dest (vulpea-db--link-dest
                             (car type-and-path) (cdr type-and-path))
                      :type (car type-and-path)
                      :pos (+ (or base-pos 0) match-start)
                      :description description)
                result))))
    (nreverse result)))

(defsubst vulpea-db--strings-no-properties (values)
  "Return VALUES list with text properties stripped from each element."
  (when values
    (mapcar #'substring-no-properties values)))

(defun vulpea-db--extract-created-date (properties)
  "Extract date from CREATED property in PROPERTIES alist.

Supports various date formats:
- \"[2025-12-08 Sun 14:30]\" - Org timestamp with time
- \"[2025-12-08]\" - Org timestamp without time
- \"2025-12-08\" - ISO date

Returns date string in YYYY-MM-DD format, or nil if not found."
  (when-let* ((created (cdr (assoc "CREATED" properties))))
    (when (string-match "\\([0-9]\\{4\\}\\)-\\([0-9]\\{2\\}\\)-\\([0-9]\\{2\\}\\)" created)
      (format "%s-%s-%s"
              (match-string 1 created)
              (match-string 2 created)
              (match-string 3 created)))))

;;; Archive Detection

(defun vulpea-db--archived-p (element properties filetags)
  "Check if ELEMENT is archived and should be excluded.

ELEMENT is either nil (for file-level) or a headline element.
PROPERTIES is the alist of properties for the element.
FILETAGS is the list of file-level tags.

Returns non-nil if the element is archived, which means:
- It has ARCHIVE_TIME property, or
- It has `org-archive-tag' directly or inherited from parent headlines,
  or from filetags."
  (when vulpea-db-exclude-archived
    (or
     ;; Check ARCHIVE_TIME property
     (assoc "ARCHIVE_TIME" properties)
     ;; Check for archive tag
     (let ((archive-tag (bound-and-true-p org-archive-tag)))
       (when archive-tag
         (or
          ;; Check filetags
          (member archive-tag filetags)
          ;; Check headline tags (direct and inherited)
          (when element
            (vulpea-db--headline-has-tag-p element archive-tag))))))))

(defun vulpea-db--exclude-children-name ()
  "Return `vulpea-db-exclude-children-property' upcased, or nil.

Property keys are compared upcased throughout extraction, so the
configured name is normalized once here and both the file-level
lookup and the ancestor walk agree on a lowercase or mixed-case
setting.

Nil when no name is configured, which turns subtree exclusion off
rather than failing on every file that has a heading."
  (when (and (stringp vulpea-db-exclude-children-property)
             (not (string-empty-p vulpea-db-exclude-children-property)))
    (upcase vulpea-db-exclude-children-property)))

(defun vulpea-db--file-excludes-headings-p (ast)
  "Check if AST's file-level drawer excludes every heading in the file.

The file-level form of `vulpea-db-exclude-children-property': the
file-level note is still indexed, no heading in the file is."
  (when-let* ((name (vulpea-db--exclude-children-name)))
    (org-not-nil
     (cdr (assoc name (vulpea-db--extract-properties ast nil))))))

(defun vulpea-db--children-excluded-p (headline key)
  "Check if an ancestor of HEADLINE excludes its descendants.

KEY is the marker property as an `org-element' keyword, built once
per file from `vulpea-db--exclude-children-name'; nil skips the
check.  An ancestor excludes the descendants by carrying it with a
value `org-not-nil' reads as true.

HEADLINE's own property is deliberately not consulted: the marker
says nothing about the heading carrying it, which is the whole point
of keeping the container indexed.

The file-level drawer is handled by the caller, which skips heading
extraction outright when it carries the property."
  (when key
    (let ((current (org-element-property :parent headline))
          (excluded nil))
      (while (and current (not excluded))
        (when (eq (org-element-type current) 'headline)
          (setq excluded (org-not-nil (org-element-property key current))))
        (setq current (org-element-property :parent current)))
      excluded)))

(defun vulpea-db--headline-has-tag-p (headline tag)
  "Check if HEADLINE has TAG directly or inherited from ancestors."
  (or
   ;; Direct tag on this headline
   (member tag (org-element-property :tags headline))
   ;; Inherited from parent headline
   (let ((parent (org-element-property :parent headline)))
     (when (and parent (eq (org-element-type parent) 'headline))
       (vulpea-db--headline-has-tag-p parent tag)))))

;;; Parse Context

(cl-defstruct vulpea-parse-ctx
  "Context for parsing a single org file.

Slots:
  path          - Absolute file path
  ast           - Complete org-element AST
  file-node     - File-level heading data (plist)
  heading-nodes - List of heading-level data (plists)
  hash          - Content hash for change detection
  mtime         - File modification time
  size          - File size in bytes"
  path
  ast
  file-node
  heading-nodes
  hash
  mtime
  size)

;;; Extractor Definition

(cl-defstruct vulpea-extractor
  "Definition of a plugin extractor.

Slots:
  name         - Symbol identifying the extractor (required, unique)
  version      - Integer schema version (default: 1).  Increasing
                 it drops and recreates the tables declared in
                 :schema and re-extracts every file, repopulating
                 them; same or lower version is a no-op.
  schema       - Database schema for plugin tables (optional)
  priority     - Execution priority, lower runs first (default: 100)
  extract-fn   - Function (ctx note-data) -> note-data (required).
                 Changes it makes to core note-data fields (:tags,
                 :links, :meta, ...) are persisted after all
                 extractors have run - both the materialized notes
                 row and the normalized tables are updated.  A nil
                 return means \"use note-data as it now stands\" -
                 in-place plist-put mutations included.
  worker-safe  - Whether extract-fn may run inside the extraction
                 worker in full-write mode (default: nil).  Requires
                 extract-fn to be a symbol the worker can resolve;
                 see worker-lib.  The extractor then writes its
                 tables through the worker's own database connection.
  worker-lib   - Feature symbol or absolute file path the worker
                 loads to make extract-fn available (optional; when
                 nil the function must already be defined after
                 loading vulpea).  If the worker cannot resolve the
                 function, it transparently falls back to streaming
                 results so the extractor runs in the main process -
                 nothing is lost, only the zero-freeze write.
  requires-ast - Whether extract-fn reads the parse context's AST.
                 Declare t when extract-fn calls
                 `vulpea-parse-ctx-ast': the file is then parsed at
                 the full object granularity regardless of
                 `vulpea-db-parse-granularity', and extraction never
                 runs in the async worker (the AST cannot cross the
                 process boundary).  Any other value means extract-fn
                 works purely from NOTE-DATA (an attachment scanner
                 reading :attach-dir, for example): extraction stays
                 fast and worker-eligible, and the extractor always
                 receives a context whose AST slot is nil - so an
                 undeclared AST reader visibly extracts nothing
                 instead of subtly missing inline objects.  The
                 default is the symbol `unset', which behaves like
                 nil but lets `vulpea-doctor' nudge authors to
                 declare their intent explicitly.
  reads-dir-locals - Whether extract-fn's output depends on
                 directory-local variables of the note's path.
                 Declare t when it does (for example reading a
                 project marker from `.dir-locals.el'): with the
                 default `auto' value of
                 `vulpea-db-sync-reindex-on-dir-locals-change',
                 autosync then force re-indexes the affected subtree
                 whenever a `.dir-locals.el' (or `.dir-locals-2.el')
                 changes, so the extractor's stored output cannot go
                 silently stale.  Same intent-declaration pattern as
                 requires-ast: the default is the symbol `unset',
                 which behaves like nil.

Example:
  (make-vulpea-extractor
   :name 'citations
   :version 1
   :priority 50
   :requires-ast t  ; my-extract-citations maps the AST
   :schema '((citations [(note-id :not-null)
                         (citekey :not-null)]
              (:foreign-key [note-id] :references notes [id]
               :on-delete :cascade)))
   :extract-fn #'my-extract-citations)"
  name
  (version 1)
  schema
  (priority 100)
  extract-fn
  (requires-ast 'unset)
  worker-safe
  worker-lib
  ;; New slots go last: accessors compile to positional access, so
  ;; inserting in the middle would break plugin bytecode compiled
  ;; against an older struct layout
  (reads-dir-locals 'unset))

(defun vulpea-extractor-requires-ast-p (extractor)
  "Return non-nil when EXTRACTOR is a declared AST reader.
Only an explicit :requires-ast t counts; nil and the default `unset'
sentinel both mean the extractor works purely from note data and
receives a parse context whose AST slot is nil."
  (eq (vulpea-extractor-requires-ast extractor) t))

(defun vulpea-extractor-reads-dir-locals-p (extractor)
  "Return non-nil when EXTRACTOR declared reading dir-locals.
Only an explicit :reads-dir-locals t counts; nil and the default
`unset' sentinel both mean the extractor's output does not depend on
directory-local variables.

Tolerates records built by plugin bytecode compiled against the
older struct layout (the inlined constructor produces records one
slot short): such an extractor cannot have declared the slot, so it
counts as nil instead of signaling out of the reaction gate, which
runs this predicate inside watcher callbacks."
  (condition-case nil
      (eq (vulpea-extractor-reads-dir-locals extractor) t)
    (args-out-of-range nil)))

;;; Core Parsing

(defcustom vulpea-db-parse-method 'temp-buffer
  "Method to use for parsing org files during sync.

This setting has dramatic performance implications. Choose the mode
that matches your configuration:

  \\='single-temp-buffer (FASTEST)
    Reuses one hidden buffer and never re-runs `org-mode'.
    - ⚡ Best throughput (about twice the default)
    - ✗ Skips `org-mode-hook' entirely
    - ✗ Ignores per-file `#+TODO', `#+PROPERTY', `org-attach-dir'
    Use when your Org setup is 100% global.

  \\='temp-buffer (DEFAULT)
    Reuses one hidden buffer but re-runs `org-mode' per file.
    - ✓ Honors file-level keywords and `org-mode-hook'
    - ✓ Supports hook-based per-file tweaks
    - ✓ Applies dir- and file-local variables (the `org-mode'
      rerun triggers `run-mode-hooks', which hacks them)
    - ⚠️ Slower if hooks are heavy (e.g., org-roam)
    Hooks can check `vulpea-db--active-parse-method' to skip work.

  \\='find-file (SLOWEST)
    Visits files with `find-file-noselect' as if opened manually.
    - ✓ Respects `.dir-locals.el' and file-visiting hooks
    - ✗ Slowest: every file goes through the full visit machinery

Measured throughput is in bench/README.md (Reference Numbers)."
  :group 'vulpea
  :type '(choice (const :tag "Single temp buffer (fastest, skips hooks)" single-temp-buffer)
          (const :tag "Temp buffer (default, runs org-mode per file)" temp-buffer)
          (const :tag "Find file (slow, respects dir-locals)" find-file)))

(defcustom vulpea-db-parse-granularity 'element
  "Granularity of the org-element parse used during extraction.

  \\='element (DEFAULT)
    Parse down to elements only; links are located afterwards by
    scanning the textual elements with org's own link parser.
    2-3x faster on large files, since the bulk of a full parse is
    spent recognizing inline objects (bold, timestamps, entities...)
    that extraction never looks at.

  \\='object
    Full org-element parse including inline objects.  This is the
    historical behavior; keep it as an escape hatch if you observe
    any extraction difference and please report such cases.

Both modes are expected to produce identical extraction results;
the test suite locks their equivalence on an adversarial corpus.
Known difference: radio links (<<<target>>> matches in plain text)
are only picked up in \\='object mode.

Extractors registered via `vulpea-db-register-extractor' with an
explicit :requires-ast t declaration may inspect inline objects, so
their presence forces a full \\='object parse (see
`vulpea-db--effective-granularity').  Other extractors do not affect
this setting - they receive a parse context whose AST slot is nil."
  :group 'vulpea
  :type '(choice (const :tag "Element granularity (fast)" element)
          (const :tag "Object granularity (full parse)" object)))

(defcustom vulpea-db-index-plain-links t
  "Whether to index plain and angle links in note bodies.

When non-nil (default), every link org recognizes is indexed:
bracketed ([[id:...][desc]]), angle (<https://...>), and plain
\(https://... or a bare type:path in running text).

When nil, only bracketed links are indexed.  Locating unbracketed
links requires scanning all body text against `org-link-plain-re' -
a large alternation over every registered link type - which is by
far the most expensive part of link extraction (~600ms of a ~3.3s
10MB re-index).  Bracketed links are found with a cheap literal
search instead.  Since links that carry the note graph (id: links)
are practically always bracketed, collections that do not query
plain links can disable this for a noticeably shorter save freeze
on large files.

Applies to both parse granularities (see
`vulpea-db-parse-granularity'), so extraction output stays
identical between them either way.  Radio links count as
unbracketed.  Links in note titles are unaffected - titles only
ever carry bracketed links.

Changing this affects what lands in the database on the next
re-index of each file; run `vulpea-db-sync-full-scan' with FORCE to
apply it everywhere at once."
  :group 'vulpea
  :type 'boolean)

(defvar vulpea-db--extractors)

(defun vulpea-db--effective-granularity ()
  "Return the parse granularity to use for the current parse.

Honors `vulpea-db-parse-granularity', except when extractor plugins
declaring :requires-ast t are registered (they may map inline
objects like citations): those force \\='object granularity.
Extractors without that declaration do not - they receive a parse
context whose AST slot is nil."
  (if (seq-some #'vulpea-extractor-requires-ast-p vulpea-db--extractors)
      'object
    vulpea-db-parse-granularity))

(defvar vulpea-db--active-parse-method nil
  "Current `vulpea-db-parse-method' while parsing.

This is let-bound during parsing so hook authors can skip expensive
work by testing it with `bound-and-true-p'.")

(defvar vulpea-db--parse-buffer nil
  "Reusable buffer for parsing org files.
Caching the buffer with `org-mode' already initialized provides
significant performance improvement (12x faster) by avoiding
repeated `org-mode' activation overhead.")

(defvar vulpea-db--parse-buffer-run-hooks t
  "Whether `org-mode' should run hooks when initializing parse buffer.")

(defvar vulpea-db--timing-data nil
  "Accumulated timing data for profiling.
Format: ((phase . total-time-ms) ...)")

(defmacro vulpea-db--with-parse-buffer (&rest body)
  "Execute BODY in a reusable parse buffer with `org-mode' initialized.

The buffer is created once and reused across multiple file parses.
This avoids the expensive `org-mode' initialization overhead (0.7ms per file)
by initializing `org-mode' only once and reusing the buffer."
  (declare (indent 0))
  `(progn
     (unless (and vulpea-db--parse-buffer
              (buffer-live-p vulpea-db--parse-buffer))
      (setq vulpea-db--parse-buffer (generate-new-buffer " *vulpea-parse*"))
      (with-current-buffer vulpea-db--parse-buffer
       (if vulpea-db--parse-buffer-run-hooks
           (org-mode)
         (delay-mode-hooks (org-mode)))))
     (with-current-buffer vulpea-db--parse-buffer
      ,@body)))

(defun vulpea-db--parse-with-temp-buffer (path rerun-org-mode)
  "Parse org file at PATH using shared temp buffer.

If RERUN-ORG-MODE is non-nil, `org-mode' (and its hooks) are executed
after loading PATH so file-local keywords and hooks are respected."
  (let ((vulpea-db--parse-buffer-run-hooks rerun-org-mode))
    (vulpea-db--with-parse-buffer
      (unwind-protect
          (let* ((t0 (current-time))

                 ;; Required in case of relative `org-attach-dir'
                 (_ (setq buffer-file-name path
                          default-directory (file-name-directory path)))

                 (_ (let ((inhibit-read-only t)
                          (inhibit-modification-hooks t))
                      (erase-buffer)
                      (insert-file-contents path)))

                 ;; Reset org-element cache after replacing buffer
                 ;; contents with inhibit-modification-hooks.  Without
                 ;; this, the cache retains stale positions from the
                 ;; previous file and org-element-parse-buffer hits
                 ;; "Invalid search bound" or marker errors.
                 (_ (when (fboundp 'org-element-cache-reset)
                      (org-element-cache-reset)))

                 (t1 (current-time))
                 (_ (when rerun-org-mode
                      (let ((delay-mode-hooks nil))
                        (org-mode))))
                 (t2 (current-time))
                 (ast (org-element-parse-buffer (vulpea-db--effective-granularity)))
                 (t3 (current-time))
                 (attrs (file-attributes path))
                 (mtime (float-time (file-attribute-modification-time attrs)))
                 (size (file-attribute-size attrs))
                 ;; Hash the buffer directly - copying a large buffer
                 ;; to a string first costs time and garbage
                 (hash (secure-hash 'sha256 (current-buffer)))
                 (file-title (vulpea-db--extract-file-title ast path))
                 (file-category (vulpea-db--file-category ast path (current-buffer)))
                 (file-node (vulpea-db--extract-file-node ast path (current-buffer) file-title file-category))
                 (heading-nodes (vulpea-db--extract-heading-nodes ast path (current-buffer) file-title file-category))
                 (t4 (current-time)))

            ;; Accumulate detailed timing if enabled
            (when vulpea-db--timing-data
              (let ((io-time (* 1000 (float-time (time-subtract t1 t0))))
                    (org-mode-time (* 1000 (float-time (time-subtract t2 t1))))
                    (parse-ast-time (* 1000 (float-time (time-subtract t3 t2))))
                    (extract-time (* 1000 (float-time (time-subtract t4 t3)))))
                (dolist (entry `((parse-io . ,io-time)
                                 (parse-org-mode . ,org-mode-time)
                                 (parse-ast . ,parse-ast-time)
                                 (parse-extract . ,extract-time)))
                  (let ((existing (assoc (car entry) vulpea-db--timing-data)))
                    (if existing
                        (setcdr existing (+ (cdr existing) (cdr entry)))
                      (push entry vulpea-db--timing-data))))))

            (make-vulpea-parse-ctx
             :path path
             :ast ast
             :file-node file-node
             :heading-nodes heading-nodes
             :hash hash
             :mtime mtime
             :size size))
        ;; Always clear buffer state - even when parsing above errors -
        ;; so the reused parse buffer is not left associated with PATH
        ;; (which would mark it modified and risk file-change tracking).
        (setq buffer-file-name nil)
        (set-buffer-modified-p nil)))))

(defun vulpea-db--parse-with-find-file (path)
  "Parse org file at PATH by visiting it, then kill the buffer.
Slower than the temp-buffer methods, but runs every file-visiting
hook and applies dir-locals.  Only for files no buffer visits: the
caller parses an open file another way, so its unsaved edits are
neither indexed nor lost."
  (let ((buffer (find-file-noselect path t)))
    (unwind-protect
        (with-current-buffer buffer
          (let* ((ast (org-element-parse-buffer (vulpea-db--effective-granularity)))
                 (attrs (file-attributes path))
                 (mtime (float-time (file-attribute-modification-time attrs)))
                 (size (file-attribute-size attrs))
                 (hash (secure-hash 'sha256 (current-buffer)))
                 (file-title (vulpea-db--extract-file-title ast path))
                 (file-category (vulpea-db--file-category ast path (current-buffer))))

            (make-vulpea-parse-ctx
             :path path
             :ast ast
             :file-node (vulpea-db--extract-file-node ast path (current-buffer) file-title file-category)
             :heading-nodes (vulpea-db--extract-heading-nodes ast path (current-buffer) file-title file-category)
             :hash hash
             :mtime mtime
             :size size)))
      ;; Nobody else had this buffer: it was visited for the parse
      (when (buffer-live-p buffer)
        (kill-buffer buffer)))))

(defun vulpea-db--parse-file (path)
  "Parse org file at PATH and return parse context.

Returns `vulpea-parse-ctx' structure with:
- Full org-element AST
- File-level node data
- Heading-level node data (if enabled)
- File metadata (hash, mtime, size)

Respects `vulpea-db-parse-method' setting for parsing approach.

For non-.org files (e.g., .org.age, .org.gpg), always uses the
`find-file' method regardless of `vulpea-db-parse-method' to
ensure decryption hooks run properly."
  (let* ((vulpea-db--active-parse-method vulpea-db-parse-method)
         ;; Keep parsing away from org-persist.  Every parse buffer
         ;; carries the parsed file's `buffer-file-name', so with the
         ;; persistent element cache on, org registers each file with
         ;; org-persist (and loads its stored cache on visit).  The
         ;; index then grows by one entry per parsed file, every cache
         ;; reset gets slower (a full sync turns quadratic), and org
         ;; writes a cache entry for every note on exit.  The cache is
         ;; reset for each file anyway, so persisting it buys nothing.
         (org-element-cache-persistent nil)
         (method (if (string-suffix-p ".org" path)
                     vulpea-db-parse-method
                   'find-file)))
    (pcase method
      ('single-temp-buffer
       (vulpea-db--parse-with-temp-buffer path nil))

      ('temp-buffer
       (vulpea-db--parse-with-temp-buffer path t))

      ('find-file
       (if (find-buffer-visiting path)
           ;; The file is open: `find-file-noselect' would hand back
           ;; that buffer, unsaved edits and all, and killing it after
           ;; the parse would throw those edits away.  Parse the saved
           ;; file in the reused buffer instead, hooks and dir-locals
           ;; still applied, and kill that buffer afterwards: find-file
           ;; is the method for encrypted files, whose decrypted text
           ;; and keywords must not linger, and a later
           ;; `single-temp-buffer' parse must not inherit this file's
           ;; settings.  The next parse creates a fresh buffer.
           (unwind-protect
               (vulpea-db--parse-with-temp-buffer path t)
             (when (buffer-live-p vulpea-db--parse-buffer)
               (with-current-buffer vulpea-db--parse-buffer
                 (set-buffer-modified-p nil))
               (kill-buffer vulpea-db--parse-buffer))
             (setq vulpea-db--parse-buffer nil))
         (vulpea-db--parse-with-find-file path)))

      (_
       (error "Unsupported vulpea-db-parse-method: %s" vulpea-db-parse-method)))))

(defun vulpea-db--attach-dir-props-p (buffer)
  "Return non-nil when BUFFER may set attach dirs through properties.

Scans for DIR / ATTACH_DIR in property drawers or #+PROPERTY
keywords, and consults `org-keyword-properties' - a #+SETUPFILE can
deliver a DIR property that never appears in the buffer text but
that `org-attach-dir' would honor through inheritance.  When none
are present, `org-attach-dir' can only ever derive the attachment
directory from the node's own ID, so extraction may skip the
per-node property lookups entirely (see `vulpea-db--attach-dir')."
  (with-current-buffer buffer
    (or (assoc-string "DIR" (bound-and-true-p org-keyword-properties) t)
        (assoc-string "ATTACH_DIR" (bound-and-true-p org-keyword-properties) t)
        (save-excursion
          (goto-char (point-min))
          (let ((case-fold-search t))
            (re-search-forward
             "^[ \t]*\\(?::\\(?:DIR\\|ATTACH_DIR\\)\\+?:\\|#\\+PROPERTY:[ \t]*\\(?:DIR\\|ATTACH_DIR\\)\\)"
             nil t))))))

(defconst vulpea-db--attach-rooted-functions
  '(org-attach-id-uuid-folder-format
    org-attach-id-ts-folder-format
    org-attach-id-fallback-folder-format)
  "Id-to-path functions of org whose paths stay inside the root.
Each returns a relative path built from the ID, so for an ID that
cannot escape (see `vulpea-db--attach-dir') the directory lands under
`org-attach-id-dir', or under org's data/ fallback.")

(defun vulpea-db--attach-root-absent-p (buffer)
  "Return non-nil when no ID-derived attach dir can exist for BUFFER.
True when `org-attach-id-dir' is nil, so there is no root to derive a
directory from, or when `org-attach-id-to-path-function-list' holds
only functions from `vulpea-db--attach-rooted-functions' and neither
`org-attach-id-dir' nor org's data/ fallback exists, both resolved
as in BUFFER.  Nothing under a missing root exists, so
`org-attach-dir-from-id' with EXISTING can only return its first
candidate (see `vulpea-db--attach-dir')."
  (with-current-buffer buffer
    (require 'org-attach)
    (or (null org-attach-id-dir)
        (and (seq-every-p (lambda (fn)
                            (memq fn vulpea-db--attach-rooted-functions))
                          org-attach-id-to-path-function-list)
             (not (file-directory-p (expand-file-name org-attach-id-dir)))
             (not (file-directory-p (expand-file-name "data/")))))))

(defun vulpea-db--attach-dir (buffer pos id props-p &optional no-root)
  "Compute attachment directory for the note with ID at POS in BUFFER.

When PROPS-P is nil the buffer contains no DIR/ATTACH_DIR properties
\(per `vulpea-db--attach-dir-props-p'), so the result is derived from
ID directly - the same value `org-attach-dir' would return, minus its
three per-node `org-entry-get' tree walks, which dominate heading
extraction cost on large files (issue #359).  Otherwise falls back to
`org-attach-dir' at POS.

NO-ROOT is the value of `vulpea-db--attach-root-absent-p' for BUFFER.
When non-nil, the ID-derived result skips the filesystem check of
each candidate directory: org returns the first candidate when none
exists.  IDs that could name a path outside the root (a leading
slash, tilde or dot, a slash, colon or backslash anywhere) keep the
check.

When `org-attach-id-dir' is nil, only a DIR/ATTACH_DIR property gives
a directory and the ID gives none.  Org signals an error there, but a
note without attachments is better than a file left out of the
database (issue #498)."
  (with-current-buffer buffer
    (require 'org-attach)
    (cond
     (props-p
      (save-excursion
        (goto-char pos)
        (if org-attach-id-dir
            (org-attach-dir nil 'no-fs-check)
          ;; With no functions to turn an ID into a path org derives
          ;; nothing from it; it expands the root anyway, so that has
          ;; to be a string
          (let ((org-attach-id-dir "data/")
                (org-attach-id-to-path-function-list nil))
            (org-attach-dir nil 'no-fs-check)))))
     ((null org-attach-id-dir) nil)
     ((and no-root
           (string-match-p "\\`[^/~.:\\][^/:\\]*\\'" id))
      (org-attach-dir-from-id id))
     (t
      (org-attach-dir-from-id id 'existing)))))

(defun vulpea-db--extract-file-title (ast path)
  "Extract file title from AST at PATH.

Returns the #+TITLE keyword value if present, otherwise the filename base."
  (let ((keywords (org-element-map ast 'keyword
                    (lambda (kw)
                      (cons (vulpea-db--string-no-properties
                             (org-element-property :key kw))
                            (vulpea-db--string-no-properties
                             (org-element-property :value kw)))))))
    (or (when-let* ((title (cdr (assoc "TITLE" keywords))))
          (vulpea-db--strip-emphasis
           (org-link-display-format title)))
        (file-name-base path))))

(defun vulpea-db--file-category (ast path buffer)
  "Resolve the file-level category from AST for PATH parsed in BUFFER.

Mirrors org's category resolution at file scope: a CATEGORY
property in the file-level property drawer wins, then the last
#+CATEGORY keyword anywhere in the file (org searches backwards, so
a later keyword shadows an earlier one), then a buffer-local
`org-category' (a symbol is converted to its name, as org does),
and finally the file's base name.

Returns (CATEGORY . SOURCE), never nil.  SOURCE names the branch
that won: the symbol `property', `keyword', `variable' or
`filename'.  Resolution happens here rather than through
`org-get-category' (which depends on buffer state the fast parse
methods never establish, see #389), so the source is known for
free: it is which branch produced the value.

Whether dir- and file-local variables populate `org-category'
depends on the parse method: \\='find-file applies them via
`find-file-noselect', \\='temp-buffer applies them because the
per-file `org-mode' rerun triggers `run-mode-hooks' (which hacks
local variables since Emacs 26), and \\='single-temp-buffer never
does - a globally customized `org-category' default is picked up
under every method.  The source records what extraction saw: a
dir-local category under \\='single-temp-buffer is `filename'.

Headings build on this value: it is the fallback when neither the
heading's own property drawer nor any ancestor's provides CATEGORY.
See `vulpea-db--extract-heading-nodes'."
  (let (category)
    (cond
     ((setq category (cdr (assoc "CATEGORY" (vulpea-db--extract-properties ast nil))))
      (cons category 'property))
     ((setq category (car (last (org-element-map ast 'keyword
                                  (lambda (kw)
                                    (when (string= "CATEGORY"
                                                   (org-element-property :key kw))
                                      (vulpea-db--string-no-properties
                                       (org-element-property :value kw))))))))
      (cons category 'keyword))
     ((setq category (buffer-local-value 'org-category buffer))
      (cons (if (symbolp category) (symbol-name category) category)
            'variable))
     (t (cons (file-name-base path) 'filename)))))

(defun vulpea-db--headline-own-category (headline)
  "Return the CATEGORY value from HEADLINE's own property drawer.

Only HEADLINE's own drawer is consulted - the one inside its
section, never a child headline's.  Property keys are matched
case-insensitively, as org does.  Returns nil when HEADLINE has no
drawer or no CATEGORY property."
  (when-let* ((section (seq-find (lambda (el)
                                   (eq (org-element-type el) 'section))
                                 (org-element-contents headline))))
    (org-element-map section 'node-property
      (lambda (prop)
        (when (string= "CATEGORY"
                       (upcase (org-element-property :key prop)))
          (vulpea-db--string-no-properties
           (org-element-property :value prop))))
      nil t)))

(defun vulpea-db--inherited-category (headline)
  "Return CATEGORY inherited from HEADLINE's ancestor headlines.

Walks up the parse tree and returns the value from the nearest
ancestor whose own property drawer carries CATEGORY - ancestors
count whether or not they are notes themselves.  Returns nil when
no ancestor provides one."
  (let ((current (org-element-property :parent headline))
        category)
    (while (and current (not category))
      (when (eq (org-element-type current) 'headline)
        (setq category (vulpea-db--headline-own-category current)))
      (setq current (org-element-property :parent current)))
    category))

(defun vulpea-db--extract-file-node (ast path buffer file-title file-category)
  "Extract file-level node data from AST in BUFFER.

PATH decides, through `vulpea-db-index-heading-level', whether
headings with an ID are notes of their own.  When they are, the file
note's links stop at them; when they are not, their content is the
file note's like that of any other heading.
FILE-TITLE is the title of the file (from #+TITLE or filename).
FILE-CATEGORY is the resolved file-level category as
\(CATEGORY . SOURCE), see `vulpea-db--file-category'.

Returns plist with:
  :id :title :title-source :aliases :tags :links :properties :meta
  :todo :priority :scheduled :deadline :closed :category
  :category-source :attach-dir :file-title

:title-source records where the title comes from: symbol `keyword'
when a #+TITLE keyword is present, `filename' when the title fell
back to the file base name.

Returns nil if:
- File has no ID property in property drawer
- File has `vulpea-db-exclude-property' set to non-nil value.
- File is archived (when `vulpea-db-exclude-archived' is non-nil)"
  (let* ((keywords (org-element-map ast 'keyword
                     (lambda (kw)
                       (cons (vulpea-db--string-no-properties
                              (org-element-property :key kw))
                             (vulpea-db--string-no-properties
                              (org-element-property :value kw))))))
         (properties (vulpea-db--extract-properties ast nil))
         (id (cdr (assoc "ID" properties)))
         (ignored (vulpea-db--excluded-p properties))
         (filetags (cl-mapcan (lambda (kw)
                                (when (string= "FILETAGS" (car kw))
                                  (split-string (cdr kw) ":" t)))
                              keywords))
         (archived (vulpea-db--archived-p nil properties filetags)))

    ;; Only index if ID exists, not explicitly ignored, and not archived
    (when (and id (not ignored) (not archived))
      (let* ((title-kw (org-element-map ast 'keyword
                         (lambda (kw)
                           (when (string= "TITLE"
                                          (org-element-property :key kw))
                             kw))
                         nil t))
             (raw-title (when title-kw
                          (vulpea-db--string-no-properties
                           (org-element-property :value title-kw))))
             (title-value-pos
              (when title-kw
                (+ (org-element-property :begin title-kw)
                   ;; skip "#+TITLE: " prefix to get to value
                   (length "#+TITLE: "))))
             (title-links (when raw-title
                            (vulpea-db--extract-links-from-string
                             raw-title title-value-pos)))
             (meta (vulpea-db--extract-meta ast))
             (links (append title-links
                            (vulpea-db--extract-links-stopping-at-notes
                             ast (not (vulpea-db--should-index-headings-p path)))))
             (aliases (vulpea-db--extract-aliases properties))
             (attach-dir (vulpea-db--attach-dir
                          buffer (point-min) id
                          (vulpea-db--attach-dir-props-p buffer)
                          (vulpea-db--attach-root-absent-p buffer))))
        (list :id id
              :title file-title
              ;; title-kw is the same first TITLE keyword that
              ;; `vulpea-db--extract-file-title' consulted, so title
              ;; and source can never disagree
              :title-source (if title-kw 'keyword 'filename)
              :aliases aliases
              :tags filetags
              :links links
              :properties properties
              :meta meta
              :todo nil
              :priority nil
              :scheduled nil
              :deadline nil
              :closed nil
              :category (car file-category)
              :category-source (cdr file-category)
              :attach-dir attach-dir
              :file-title file-title)))))

(defun vulpea-db--extract-closed-from-logbook (section buffer)
  "Extract the most recent completion timestamp from SECTION's LOGBOOK.

SECTION is the `section' element of a headline (its own direct
content, excluding any child headlines).  BUFFER is the buffer the
AST was parsed from, used to read the raw drawer text.

Scans the LOGBOOK drawer for state-change log entries of the form

    - State \"DONE\" from \"...\" [timestamp]

and returns the raw timestamp string of the most recent such entry
\(for example \"[2024-08-13 Tue 09:41]\"), or nil when SECTION has no
LOGBOOK drawer or no matching entry.

This is a fallback for the common `org-mode' workflow where the
completion time is recorded only in the LOGBOOK (via `org-log-done'
state logging) rather than on a `CLOSED:' planning line."
  (when (and section buffer)
    (let (timestamps)
      (org-element-map section 'drawer
        (lambda (drawer)
          (when (string= "LOGBOOK"
                         (upcase (or (org-element-property :drawer-name drawer)
                                     "")))
            (let ((beg (org-element-property :contents-begin drawer))
                  (end (org-element-property :contents-end drawer)))
              (when (and beg end)
                (with-current-buffer buffer
                  (save-excursion
                    (save-match-data
                      (goto-char beg)
                      (while (re-search-forward
                              "State[ \t]+\"DONE\"[^][\n]*\\(\\[[^]\n]+\\]\\)"
                              end t)
                        (push (match-string-no-properties 1)
                              timestamps))))))))))
      ;; Log timestamps share a fixed-width \"[YYYY-MM-DD ...\" prefix, so
      ;; a lexicographic comparison orders them chronologically.  The
      ;; greatest is the most recent completion.
      (car (sort timestamps #'string>)))))

(defun vulpea-db--extract-heading-nodes (ast path buffer file-title file-category)
  "Extract heading-level nodes from AST at PATH in BUFFER.

FILE-TITLE is the title of the file containing the headings.
FILE-CATEGORY is the resolved file-level category as
\(CATEGORY . SOURCE), see `vulpea-db--file-category'; a heading falls
back to it when neither its own property drawer nor any ancestor's
provides CATEGORY, so every heading ends up with a non-nil category,
same as org.  A drawer hit records the `property' source; the
fallback carries the file's source along with its value.

Returns list of plists, one per heading with ID property.
Each plist has same structure as file-node.

Skips headings that:
- Have no ID property
- Have `vulpea-db-exclude-property' set to non-nil value.
- Sit under a heading (or in a file) whose
  `vulpea-db-exclude-children-property' is set to a non-nil value.
- Are archived (when `vulpea-db-exclude-archived' is non-nil)

Respects `vulpea-db-index-heading-level' setting."
  (when (and (vulpea-db--should-index-headings-p path)
             ;; A file-level marker takes every heading with it, so
             ;; there is nothing to walk.
             (not (vulpea-db--file-excludes-headings-p ast)))
    ;; Extract filetags once for archive checking and tag inheritance
    (let* ((filetags (apply #'append
                            (org-element-map ast 'keyword
                              (lambda (kw)
                                (when (string= "FILETAGS"
                                               (org-element-property :key kw))
                                  (split-string
                                   (org-element-property :value kw)
                                   ":" t))))))
           ;; One scan for DIR/ATTACH_DIR properties gates the cheap
           ;; ID-derived attach-dir path for every heading
           (attach-props-p (vulpea-db--attach-dir-props-p buffer))
           ;; And one check of the attachment root spares every
           ;; heading a filesystem lookup when there is no root
           (attach-no-root (vulpea-db--attach-root-absent-p buffer))
           ;; Interned once rather than per heading in the ancestor walk
           (children-key (when-let* ((name (vulpea-db--exclude-children-name)))
                           (intern (concat ":" name)))))
      (org-element-map ast 'headline
        (lambda (headline)
          (when-let* ((id (org-element-property :ID headline)))
            (let* ((properties (vulpea-db--extract-properties ast headline))
                   (ignored (vulpea-db--excluded-p properties))
                   (disowned (vulpea-db--children-excluded-p headline children-key))
                   (archived (vulpea-db--archived-p headline properties filetags)))
              ;; Only index if not explicitly ignored and not archived
              (unless (or ignored disowned archived)
                (let* ((title (vulpea-db--strip-statistics-cookies
                               (vulpea-db--strip-emphasis
                                (org-link-display-format
                                 (vulpea-db--string-no-properties
                                  (org-element-property :raw-value headline))))))
                       (inherited-tags
                        (when org-use-tag-inheritance
                          (let (parent-tags
                                (current headline))
                            ;; Walk bottom-up, but build top-down order
                            ;; by prepending each level's tags to the
                            ;; accumulator (outermost ends up first).
                            (while (setq current (org-element-property :parent current))
                              (when (eq (org-element-type current) 'headline)
                                (let (level-tags)
                                  (dolist (tag (vulpea-db--strings-no-properties
                                               (org-element-property :tags current)))
                                    (when (org-tag-inherit-p tag)
                                      (push tag level-tags)))
                                  (setq parent-tags
                                        (append (nreverse level-tags)
                                                parent-tags)))))
                            ;; Prepend inheritable filetags
                            (let (filtered-filetags)
                              (dolist (tag filetags)
                                (when (org-tag-inherit-p tag)
                                  (push tag filtered-filetags)))
                              (append (nreverse filtered-filetags)
                                      parent-tags)))))
                       (tags (seq-uniq
                              (append inherited-tags
                                      (vulpea-db--strings-no-properties
                                       (org-element-property :tags headline)))))
                       (level (org-element-property :level headline))
                       (pos (org-element-property :begin headline))
                       (todo (vulpea-db--string-no-properties
                              (org-element-property :todo-keyword headline)))
                       (priority (org-element-property :priority headline))
                       (scheduled (org-element-property :scheduled headline))
                       (deadline (org-element-property :deadline headline))
                       (closed (org-element-property :closed headline))
                       ;; Extract meta from the section element (first child of headline)
                       ;; because org-element-map with NO-RECURSION 'headline won't
                       ;; descend into a headline element itself
                       (section (seq-find (lambda (el)
                                            (eq (org-element-type el) 'section))
                                          (org-element-contents headline)))
                       (meta (when section
                               (vulpea-db--extract-meta section)))
                       (closed-str
                        (or (when closed
                              (vulpea-db--string-no-properties
                               (org-element-property :raw-value closed)))
                            ;; Fallback: tasks whose completion time is
                            ;; recorded only in the LOGBOOK drawer (State
                            ;; "DONE" entries) rather than on a CLOSED
                            ;; planning line.  Gate on done-state to mirror
                            ;; org dropping CLOSED when a task is reopened.
                            (when (eq (org-element-property :todo-type headline)
                                      'done)
                              (vulpea-db--extract-closed-from-logbook
                               section buffer))))
                       (category (if-let* ((own (or (cdr (assoc "CATEGORY" properties))
                                                    (vulpea-db--inherited-category headline))))
                                     (cons own 'property)
                                   file-category))
                       (raw-title (vulpea-db--string-no-properties
                                   (org-element-property :raw-value headline)))
                       (title-start (+ pos level 1 ; stars + space
                                     (if todo (+ (length todo) 1) 0)
                                     (if priority 5 0))) ; "[#X] " incl. trailing space
                       (title-links (vulpea-db--extract-links-from-string
                                     raw-title title-start))
                       (links (append title-links
                                      (vulpea-db--extract-links headline t)))
                       (outline-path (let (path
                                           (current headline))
                                       (while (setq current (org-element-property :parent current))
                                         (when (eq (org-element-type current) 'headline)
                                           (push (vulpea-db--strip-statistics-cookies
                                                  (vulpea-db--strip-emphasis
                                                   (org-link-display-format
                                                    (vulpea-db--string-no-properties
                                                     (org-element-property :raw-value current)))))
                                                 path)))
                                       path))
                       (attach-dir (vulpea-db--attach-dir
                                    buffer pos id attach-props-p
                                    attach-no-root)))

                  (list :id id
                        :level level
                        :pos pos
                        :title title
                        :title-source 'heading
                        :aliases (vulpea-db--extract-aliases properties)
                        :tags tags
                        :links links
                        :properties properties
                        :meta meta
                        :todo todo
                        :priority priority
                        :scheduled (when scheduled
                                     (vulpea-db--string-no-properties
                                      (org-element-property :raw-value scheduled)))
                        :deadline (when deadline
                                    (vulpea-db--string-no-properties
                                     (org-element-property :raw-value deadline)))
                        :closed closed-str
                        :category (car category)
                        :category-source (cdr category)
                        :outline-path outline-path
                        :attach-dir attach-dir
                        :file-title file-title))))))))))

(defun vulpea-db--should-index-headings-p (path)
  "Check if headings should be indexed for PATH.

Respects `vulpea-db-index-heading-level' setting:
- t: always index headings
- nil: never index headings
- function: call with path, use result"
  (pcase vulpea-db-index-heading-level
    ('t t)
    ('nil nil)
    ((pred functionp) (funcall vulpea-db-index-heading-level path))
    (_ t)))

;;; Extractors

(defun vulpea-db--extract-aliases (properties)
  "Extract aliases from PROPERTIES alist.

Looks for property defined by `vulpea-buffer-alias-property'.
Handles both quoted aliases (with spaces) and unquoted aliases properly.
Strips org links and emphasis markers from each alias.

The property name is matched case-insensitively (see
`vulpea-db--property-value'), so a lowercase or mixed-case
`vulpea-buffer-alias-property' still matches."
  (when-let* ((aliases-str (vulpea-db--property-value
                            vulpea-buffer-alias-property properties)))
    (setq aliases-str (string-trim aliases-str))
    (let ((result nil)
          (pos 0))
      (while (< pos (length aliases-str))
        ;; Skip whitespace
        (while (and (< pos (length aliases-str))
                    (= (aref aliases-str pos) ? ))
          (setq pos (1+ pos)))
        (when (< pos (length aliases-str))
          (let ((char (aref aliases-str pos)))
            (cond
             ;; Quoted alias - find matching closing quote
             ((= char ?\")
              (let ((end (string-match "\"" aliases-str (1+ pos))))
                (if end
                    (progn
                      (push (vulpea-db--strip-emphasis
                             (org-link-display-format
                              (substring aliases-str (1+ pos) end)))
                            result)
                      (setq pos (1+ end)))
                  (error "Unmatched quote in %s" vulpea-buffer-alias-property))))
             ;; Unquoted alias - find next space or end of string
             (t
              (let ((end (or (string-match " " aliases-str pos)
                             (length aliases-str))))
                (push (vulpea-db--strip-emphasis
                       (org-link-display-format
                        (substring aliases-str pos end)))
                      result)
                (setq pos end)))))))
      (nreverse result))))

(defun vulpea-db--extract-properties (ast-or-node &optional headline)
  "Extract properties from AST-OR-NODE.

If HEADLINE is provided, extract from that headline.
Otherwise extract from file-level (property drawer).

Returns alist of (key . value) pairs."
  (let ((node (or headline ast-or-node)))
    (org-element-map node 'property-drawer
      (lambda (drawer)
        (org-element-map drawer 'node-property
          (lambda (prop)
            (cons (upcase (vulpea-db--string-no-properties
                          (org-element-property :key prop)))
                  (vulpea-db--string-no-properties
                   (org-element-property :value prop))))))
      nil t
      ;; When extracting file-level properties, don't recurse into
      ;; headlines — otherwise the first heading's property drawer
      ;; is mistakenly returned as the file-level one.
      (unless headline 'headline))))

(defun vulpea-db--property-value (name properties)
  "Return value of property NAME from PROPERTIES alist.

PROPERTIES comes from `vulpea-db--extract-properties', which
upcases every key.  NAME is upcased before lookup, so a lowercase
or mixed-case configured property name still matches, the same way
org itself treats property names.  This is the same normalization
`vulpea-db--exclude-children-name' does for the subtree marker.

A NAME that is not a non-empty string returns nil rather than
signaling, so a property name customized to nil turns its feature
off instead of breaking extraction for every file."
  (when (and (stringp name) (not (string-empty-p name)))
    (cdr (assoc (upcase name) properties))))

(defun vulpea-db--excluded-p (properties)
  "Return non-nil when PROPERTIES exclude the note from indexing.

Checks the property named by `vulpea-db-exclude-property',
case-insensitively.  Any non-nil value excludes, so the property
may carry a reason instead of a plain t."
  (org-not-nil (vulpea-db--property-value vulpea-db-exclude-property
                                          properties)))

(defun vulpea-db--generated-element-p (element)
  "Return non-nil when ELEMENT is generated content.
Dynamic blocks are rewritten by `org-update-dblock' and elements
carrying a #+RESULTS keyword are babel output.  Both are regenerated
views rather than statements the note makes, so links and metadata
inside them are not extracted."
  (or (eq (org-element-type element) 'dynamic-block)
      (org-element-property :results element)))

(defun vulpea-db--inside-generated-p (node)
  "Return non-nil when NODE is generated content or nested in one.
See `vulpea-db--generated-element-p'."
  (let ((found nil))
    (while (and node (not found))
      (setq found (vulpea-db--generated-element-p node)
            node (org-element-property :parent node)))
    found))

(defun vulpea-db--extract-links (ast-or-node &optional no-recursion)
  "Extract all links from AST-OR-NODE.

Returns list of plists with :dest, :type, and :pos.
Captures all link types: id:, roam:, file:, http:, https:,
attachment:, elisp:, and any other `org-mode' link type.

If NO-RECURSION is non-nil, stops recursion at note boundaries
\(headlines with an ID property).  Links inside non-note subtrees
are collected as part of the current node.  This prevents links
from child notes leaking to the parent while still capturing
links from plain (non-note) subtrees.

Links inside generated content (dynamic blocks and babel results,
see `vulpea-db--generated-element-p') are never extracted."
  (if no-recursion
      (vulpea-db--extract-links-stopping-at-notes ast-or-node)
    ;; Normal case: search everything except generated content
    (org-element-map ast-or-node 'link
      (lambda (link)
        (let ((type (org-element-property :type link))
              (path (org-element-property :path link))
              (pos (org-element-property :begin link))
              (desc (when-let* ((contents (org-element-contents link)))
                      (substring-no-properties
                       (org-element-interpret-data contents)))))
          (when (and type path
                     (or vulpea-db-index-plain-links
                         (eq (org-element-property :format link) 'bracket))
                     (not (vulpea-db--inside-generated-p link)))
            (list :dest (vulpea-db--link-dest type path)
                  :type type :pos pos :description desc)))))))

(defun vulpea-db--extract-links-stopping-at-notes (node &optional no-heading-notes)
  "Extract links from NODE, stopping at note boundaries.

Collects links from NODE but does not descend into child
headlines that have an ID property (note boundaries).  Links
inside non-note child headlines are included.

When NO-HEADING-NOTES is non-nil, headings are not indexed as notes
for this file, so no headline is a boundary and every link below
NODE is collected."
  (let ((result nil))
    (vulpea-db--walk-links-skipping-notes
     node (lambda (link) (push link result)) no-heading-notes)
    (nreverse result)))

(defun vulpea-db--region-links (start end callback)
  "Collect links between START and END in the current buffer.

Used for element-granularity ASTs, where textual elements carry no
parsed objects.  Candidates are located with `org-link-any-re' - or,
when `vulpea-db-index-plain-links' is nil, with a much cheaper
literal search for \"[[\" - and parsed with
`org-element-link-parser', org's own parser, so type, path, and
description semantics match a full object parse.

CALLBACK is called with a plist (:dest :type :pos :description) for
each link found.

Links inside inline verbatim/code markup (=...= and ~...~) or macro
calls ({{{...}}}) are excluded, matching the full object parse:
those objects hide their contents from org's link recognition.

Most text holds no link at all.  Every link org recognizes contains
\"[[\" or the colon after its type, so a region with neither is
skipped without running the link regexp, and the exclusion spans
are only computed once a candidate turns up."
  (let ((exclusions 'unknown))
    (save-excursion
      (goto-char start)
      (while (if vulpea-db-index-plain-links
                 ;; The cheap search rules out the rest of the region
                 ;; before the expensive one scans it
                 (and (save-excursion (re-search-forward "\\[\\[\\|:" end t))
                      (re-search-forward org-link-any-re end t))
               (search-forward "[[" end t))
        ;; Capture the match bound before calling the parser:
        ;; `org-element-link-parser' runs its own regexps and clobbers
        ;; the global match data, so reading `match-end' after it can
        ;; move point backwards and loop forever
        (let ((candidate-end (match-end 0))
              (candidate-start (match-beginning 0)))
          (when (eq exclusions 'unknown)
            (setq exclusions (vulpea-db--region-link-exclusions start end)))
          (if (vulpea-db--pos-excluded-p candidate-start exclusions)
              (goto-char candidate-end)
            (goto-char candidate-start)
            (let ((link (org-element-link-parser)))
              (if (not link)
                  (goto-char candidate-end)
                (let ((type (org-element-property :type link))
                      (path (org-element-property :path link))
                      (pos (org-element-property :begin link))
                      (cb (org-element-property :contents-begin link))
                      (ce (org-element-property :contents-end link)))
                  (when (and type path)
                    (funcall callback
                             (list :dest (vulpea-db--link-dest type path)
                                   :type type :pos pos
                                   :description (when (and cb ce)
                                                  (buffer-substring-no-properties
                                                   cb ce)))))
                  ;; Jumping to the link's end also skips over any plain
                  ;; link inside this link's description, which a full
                  ;; object parse would not surface either.  The link end
                  ;; is strictly after the match beginning, so the loop
                  ;; always advances.
                  (goto-char (min end (org-element-property :end link))))))))))))

(defun vulpea-db--region-link-exclusions (start end)
  "Return spans in [START, END) whose contents hide links from org.
Covers inline verbatim/code markup (`org-verbatim-re') and macro
calls; a full object parse never surfaces links inside either."
  (let (spans)
    (save-excursion
      (goto-char start)
      (while (re-search-forward org-verbatim-re end t)
        (push (cons (match-beginning 2) (match-end 2)) spans)
        ;; Overlapping emphasis: resume inside the match so adjacent
        ;; spans are still found, but always advance
        (goto-char (max (1+ (match-beginning 2)) (match-end 2))))
      (goto-char start)
      (while (re-search-forward "{{{[^}\n]*}}}" end t)
        (push (cons (match-beginning 0) (match-end 0)) spans)))
    spans))

(defun vulpea-db--pos-excluded-p (pos exclusions)
  "Return non-nil when POS falls inside one of EXCLUSIONS."
  (seq-some (lambda (span)
              (and (>= pos (car span)) (< pos (cdr span))))
            exclusions))

(defun vulpea-db--walk-links-skipping-notes (node callback &optional no-heading-notes)
  "Walk NODE collecting links via CALLBACK, skipping note headlines.

CALLBACK is called with a plist (:dest :type :pos :description) for
each link.  Descends into child headlines only if they lack an ID
property, and never into generated content (see
`vulpea-db--generated-element-p').  With NO-HEADING-NOTES non-nil,
headlines with an ID are not notes and are walked like the rest.

Works on both object- and element-granularity ASTs: parsed link
objects are collected directly, while textual elements that carry no
parsed objects (element granularity) are scanned in the buffer via
`vulpea-db--region-links'.  For the latter the current buffer must be
the buffer NODE was parsed from."
  (dolist (child (org-element-contents node))
    (let ((child-type (org-element-type child)))
      (cond
       ;; Dynamic block or babel results: skip, it is generated
       ((vulpea-db--generated-element-p child)
        nil)
       ;; Link element: collect it
       ((eq child-type 'link)
        (let ((type (org-element-property :type child))
              (path (org-element-property :path child))
              (pos (org-element-property :begin child))
              (desc (when-let* ((contents (org-element-contents child)))
                      (substring-no-properties
                       (org-element-interpret-data contents)))))
          (when (and type path
                     (or vulpea-db-index-plain-links
                         (eq (org-element-property :format child) 'bracket)))
            (funcall callback
                     (list :dest (vulpea-db--link-dest type path)
                           :type type :pos pos :description desc)))))
       ;; Headline with ID: skip (note boundary)
       ((and (eq child-type 'headline)
             (not no-heading-notes)
             (org-element-property :ID child))
        nil)
       ;; Headline without ID: extract title links, then recurse
       ((eq child-type 'headline)
        (let* ((raw-value (org-element-property :raw-value child))
               (h-level (org-element-property :level child))
               (h-todo (org-element-property :todo-keyword child))
               (h-priority (org-element-property :priority child))
               (h-begin (org-element-property :begin child))
               (title-start (+ h-begin h-level 1
                               (if h-todo (+ (length h-todo) 1) 0)
                               ;; "[#X] " incl. trailing space
                               (if h-priority 5 0))))
          (when raw-value
            (dolist (link (vulpea-db--extract-links-from-string
                          raw-value title-start))
              (funcall callback link))))
        (vulpea-db--walk-links-skipping-notes child callback no-heading-notes))
       ;; Textual element without parsed objects (element
       ;; granularity): scan its buffer region for links
       ((and (memq child-type '(paragraph verse-block table-row))
             (not (org-element-contents child))
             (org-element-property :contents-begin child))
        (vulpea-db--region-links
         (org-element-property :contents-begin child)
         (org-element-property :contents-end child)
         callback))
       ;; Anything else (section, paragraph, etc.): recurse
       ((org-element-contents child)
        (vulpea-db--walk-links-skipping-notes child callback no-heading-notes))))))

(defun vulpea-db--normalize-timestamps (string)
  "Normalize org timestamps in STRING as an object parse prints them.
Day names are canonicalized (sat becomes Sat); anything
`org-timestamp-from-string' cannot parse is left untouched."
  (if (not (string-match-p org-ts-regexp-both string))
      string
    (replace-regexp-in-string
     org-ts-regexp-both
     (lambda (match)
       ;; The parser runs its own regexps; protect the match data
       ;; replace-regexp-in-string is iterating with
       (save-match-data
         (if-let* ((ts (org-timestamp-from-string match)))
             (org-element-interpret-data ts)
           match)))
     string t t)))

(defun vulpea-db--extract-meta (element)
  "Extract metadata from ELEMENT (AST or headline element).

Metadata is defined by the first description list:
  - key :: value
  - key :: value2

Description lists inside generated content (dynamic blocks and
babel results, see `vulpea-db--generated-element-p') are skipped.

Returns alist of (key . values) where values is list of strings.
Both keys and values are in document order, a repeated key keeping
the position of its first occurrence.  Link values are stored as
interpreted strings.

Works on both object- and element-granularity ASTs.  At element
granularity the item tag is a raw string and the value element
carries no parsed objects, so the value is read from the buffer
directly; the current buffer must then be the buffer ELEMENT was
parsed from."
  (let* ((pls (org-element-map element 'plain-list #'identity nil nil 'headline))
         (pl (seq-find
              (lambda (pl)
                (and (equal 'descriptive
                            (org-element-property :type pl))
                     (not (vulpea-db--inside-generated-p pl))))
              pls))
         (meta-alist nil))
    (when pl
      (let ((items (org-element-map pl 'item #'identity)))
        (dolist (item items)
          (let* ((tag-contents (org-element-property :tag item))
                 (key (cond
                       ;; Element granularity: tag is a raw string
                       ((stringp tag-contents)
                        (substring-no-properties (string-trim tag-contents)))
                       (tag-contents
                        (substring-no-properties
                         (string-trim
                          (org-element-interpret-data
                           (org-element-contents tag-contents)))))))
                 (value-el (car (org-element-contents item)))
                 (value (cond
                         ((and value-el (org-element-contents value-el))
                          (substring-no-properties
                           (string-trim
                            (org-element-interpret-data value-el))))
                         ;; Element granularity: no parsed objects,
                         ;; read the raw buffer text.  Timestamps are
                         ;; re-interpreted so day names normalize the
                         ;; way a full object parse would print them.
                         (value-el
                          (when-let* ((cb (org-element-property
                                           :contents-begin value-el))
                                      (ce (org-element-property
                                           :contents-end value-el)))
                            (vulpea-db--normalize-timestamps
                             (string-trim
                              (buffer-substring-no-properties cb ce))))))))
            (when (and key value)
              (let ((existing (assoc key meta-alist)))
                (if existing
                    (setcdr existing (append (cdr existing) (list value)))
                  (push (cons key (list value)) meta-alist))))))))
    (nreverse meta-alist)))

;;; Extractor Registry

(defvar vulpea-db--extractors nil
  "List of registered extractors.

Each extractor is a `vulpea-extractor' struct.")

(defun vulpea-db--apply-plugin-schema (extractor)
  "Apply database schema from EXTRACTOR if present.

Creates tables defined in the extractor's :schema field.
Schema format matches `vulpea-db--schema':
  ((table-name
    [(column-name :constraints...)]
    (:unique [columns])
    (:foreign-key [columns] :references table [columns]))
   ...)

On a version increase the declared tables are dropped, recreated
from the current schema and the files cache is cleared, so every
file is re-extracted on the next scan - the same mechanism as a
parser epoch change (see `vulpea-db--init').  Plugin tables are
recomputable caches, so the drop loses nothing.  Tables are matched
by the current schema: a table renamed across versions leaves the
old one behind.  Same or lower version is a no-op.

Also registers the schema version in schema-registry table."
  (when-let* ((schema (vulpea-extractor-schema extractor))
             (name (vulpea-extractor-name extractor))
             (version (vulpea-extractor-version extractor)))
    (let ((db (vulpea-db)))
      ;; Check if schema already applied at this version
      (let ((existing-version
             (caar (emacsql db
                            [:select [version] :from schema-registry
                             :where (= name $s1)]
                            (symbol-name name)))))
        (unless (and existing-version (>= existing-version version))
          (vulpea-db--with-transaction db
            ;; Version increase: the declared tables are stale caches.
            ;; Drop them and force a full re-extraction, like a parser
            ;; epoch bump. See vulpea#390.
            (when existing-version
              (dolist (table-spec schema)
                (emacsql db [:drop-table :if-exists $i1] (car table-spec)))
              (emacsql db [:delete :from files])
              (setq vulpea-db--plugin-schema-changed t))

            ;; Create tables from schema
            (dolist (table-spec schema)
              (emacsql db [:create-table :if-not-exists $i1 $S2]
                       (car table-spec)
                       (cdr table-spec)))

            ;; Register schema version
            (emacsql db [:insert :or :replace :into schema-registry
                         :values $v1]
                     (list (vector (symbol-name name)
                                   version
                                   (format-time-string "%Y-%m-%d %H:%M:%S")))))
          (when existing-version
            (message "Vulpea: Plugin %s schema updated (v%s -> v%s), re-index needed..."
                     name existing-version version)))))))

(defun vulpea-db-register-extractor (extractor-or-name &optional fn)
  "Register an extractor.

EXTRACTOR-OR-NAME can be:
- A `vulpea-extractor' struct (recommended)
- A symbol NAME with FN function (backward compatible)

When using the struct form:
  (vulpea-db-register-extractor
   (make-vulpea-extractor
    :name \\='my-extractor
    :version 1
    :priority 50
    :extract-fn #\\='my-extract-fn))

When using the simple form (backward compatible):
  (vulpea-db-register-extractor \\='my-extractor #\\='my-extract-fn)

FN should be a function taking (ctx note-data) where:
- ctx is a `vulpea-parse-ctx' structure; its AST slot is nil unless
  the extractor declares :requires-ast t (the simple form cannot,
  so AST readers must use the struct form)
- note-data is the plist being built for the note

FN should return updated note-data plist.  Changes it makes to core
note-data fields (:tags, :links, :meta, ...) are persisted: the
materialized notes row is updated and the normalized tables
re-synced after all extractors have run.  Returning nil means \"use
note-data as it now stands\" - in-place mutations included."
  (let ((extractor
         (cond
          ;; New struct form
          ((vulpea-extractor-p extractor-or-name)
           extractor-or-name)
          ;; Old simple form (backward compatible)
          ((and (symbolp extractor-or-name) fn)
           (make-vulpea-extractor
            :name extractor-or-name
            :extract-fn fn))
          (t
           (error "Invalid extractor: %S" extractor-or-name)))))
    ;; Validate extractor
    (unless (vulpea-extractor-name extractor)
      (error "Extractor must have a :name"))
    (unless (vulpea-extractor-extract-fn extractor)
      (error "Extractor must have an :extract-fn"))
    ;; Apply schema if present
    (vulpea-db--apply-plugin-schema extractor)

    ;; Remove existing extractor with same name
    (setq vulpea-db--extractors
          (cl-remove (vulpea-extractor-name extractor)
                     vulpea-db--extractors
                     :key #'vulpea-extractor-name))
    ;; Add new extractor
    (push extractor vulpea-db--extractors)
    ;; Sort by priority (lower priority runs first)
    (setq vulpea-db--extractors
          (sort vulpea-db--extractors
                (lambda (a b)
                  (< (vulpea-extractor-priority a)
                     (vulpea-extractor-priority b)))))
    ;; A running extraction worker mirrors the extractor registry;
    ;; keep it in sync (fboundp: vulpea-db-worker requires this file)
    (when (fboundp 'vulpea-db-worker-refresh-settings)
      (vulpea-db-worker-refresh-settings))
    extractor))

(defun vulpea-db-unregister-extractor (name)
  "Unregister extractor with NAME."
  (setq vulpea-db--extractors
        (cl-remove name vulpea-db--extractors
                   :key #'vulpea-extractor-name)))

(defun vulpea-db-get-extractor (name)
  "Get registered extractor by NAME.

Returns `vulpea-extractor' struct or nil if not found."
  (cl-find name vulpea-db--extractors
           :key #'vulpea-extractor-name))

(defun vulpea-db--run-extractors (ctx note-data)
  "Run all registered extractors on NOTE-DATA with CTX.

Extractors are run in priority order (lower priority first).
Returns updated note-data after all extractors have run; the caller
persists changes to core fields (see
`vulpea-db--run-note-extractors').  An extractor that returns nil
is treated as returning note-data as it now stands - in-place
mutations included.  The historical contract discarded return
values entirely, so plugins ending in a `when'-guarded insert must
stay harmless.

Only extractors declaring :requires-ast t see the AST slot of CTX;
every other extractor receives a copy whose AST is nil.  Handing
them whatever tree the core parse happened to produce would be
non-deterministic - sometimes the full object tree, sometimes the
degraded element-granularity one, and nil when results arrive from
the async worker.  An AST reader that forgot the declaration then
fails visibly on first test instead of subtly missing inline
objects."
  (let (ast-free-ctx)
    (cl-reduce
     (lambda (data extractor)
       (or (funcall (vulpea-extractor-extract-fn extractor)
                    (cond
                     ((vulpea-extractor-requires-ast-p extractor) ctx)
                     ((null (vulpea-parse-ctx-ast ctx)) ctx)
                     (t (or ast-free-ctx
                            (setq ast-free-ctx
                                  (let ((copy (copy-vulpea-parse-ctx ctx)))
                                    (setf (vulpea-parse-ctx-ast copy) nil)
                                    copy)))))
                    data)
           data))
     vulpea-db--extractors
     :initial-value note-data)))

;;; Update File

(defvar vulpea-db-note-index-filter-functions nil
  "Abnormal hook to veto notes before they are indexed.

Each function is called with the `vulpea-note' that is about to be
inserted while `vulpea-db-update-file' processes a file, and should
return non-nil to allow indexing it or nil to skip it.  A note is
indexed only when every function allows it
\(`run-hook-with-args-until-failure').  Functions may also emit warnings.

Handlers see the note built from the file currently being synced, so
they observe the live on-disk content.  This is the supported way to
react to a note as it enters the database - for example to surface
schema violations (see `vulpea-db-schema-validation-action') or to keep
whole regions of a file out of it.

The note carries the fields needed to reason about it without touching
the database: `vulpea-note-id', `vulpea-note-path',
`vulpea-note-level' (0 for file-level notes),
`vulpea-note-outline-path', `vulpea-note-title',
`vulpea-note-title-source', `vulpea-note-tags',
`vulpea-note-aliases', `vulpea-note-meta', `vulpea-note-links',
`vulpea-note-properties', `vulpea-note-category',
`vulpea-note-category-source' and `vulpea-note-file-title'.  Other
fields are unset.

Values are the ones extraction produced.  Handlers run before
extractors do, so a field an extractor rewrites (see
`vulpea-db--extractor-persisted-fields') can end up stored with a
different value than the one the handler saw.

This is an extension point, not a setting: attach to it with
`add-hook', which is why it is deliberately not a `defcustom'.
Overwriting the value (with `setq' or the `:custom' keyword of
`use-package') would detach every other handler, including the
schema validation one.")

(defun vulpea-db--note-from-data (data path level)
  "Build a `vulpea-note' from extraction DATA for PATH at LEVEL.
Only the fields needed to reason about a note (identity, place in the
outline, tags, meta, links) are populated.  Used to present the note to
`vulpea-db-note-index-filter-functions' before insertion."
  (make-vulpea-note
   :id (plist-get data :id)
   :path path
   :level level
   :title (plist-get data :title)
   :title-source (plist-get data :title-source)
   :tags (plist-get data :tags)
   :aliases (plist-get data :aliases)
   :meta (plist-get data :meta)
   :links (plist-get data :links)
   :properties (plist-get data :properties)
   :category (plist-get data :category)
   :category-source (plist-get data :category-source)
   ;; File-level data carries no :outline-path, which is also the
   ;; right value for a note that is not nested under anything.
   :outline-path (plist-get data :outline-path)
   :file-title (plist-get data :file-title)))

(defun vulpea-db--note-allowed-p (data path level)
  "Return non-nil when the note in DATA (at PATH, LEVEL) may be indexed.
Runs `vulpea-db-note-index-filter-functions'; with no handlers the note
is always allowed and no note object is built."
  (or (null vulpea-db-note-index-filter-functions)
      (run-hook-with-args-until-failure
       'vulpea-db-note-index-filter-functions
       (vulpea-db--note-from-data data path level))))

(defun vulpea-db-update-file (path)
  "Parse and update database for file at PATH.

Returns number of notes updated (file-level + headings)."
  (let* ((t0 (current-time))
         (ctx (vulpea-db--parse-file path))
         (t1 (current-time))
         (parse-time (* 1000 (float-time (time-subtract t1 t0)))))
    ;; Accumulate parse timing
    (when vulpea-db--timing-data
      (let ((parse-entry (assoc 'parse vulpea-db--timing-data)))
        (if parse-entry
            (setcdr parse-entry (+ (cdr parse-entry) parse-time))
          (push (cons 'parse parse-time) vulpea-db--timing-data))))
    (vulpea-db--apply-parse-ctx ctx)))

(defvar vulpea-db--org-id-files-seen (make-hash-table :test 'equal)
  "Session shadow of the paths known to be on `org-id-files'.
`org-id-files' is a list; a `member' scan per registered file is
quadratic over a full rebuild - minutes at 100k files.  The shadow
answers membership in O(1) and is the only check made.  It is seeded
from `org-id-files' the first time registration finds the list
non-empty and the shadow empty, which is how a fresh session looks
once `org-id-locations-load' has run, and cleared whenever the list
is observed empty (an external reset).  It can drift from the list:
a stale positive leaves a path unlisted, a stale negative (a path
pushed by `org-id-add-location' behind the shadow's back) lists it
twice.  Both are harmless - id lookups go through `org-id-locations'
regardless, and `org-id-update-id-locations' dedups the list before
scanning it.")

(defvar vulpea-db--org-id-abbrev-cache (make-hash-table :test 'equal)
  "Directory to its `abbreviate-file-name' spelling, for this session.
See `vulpea-db--org-id-abbreviate'.")

(defvar vulpea-db--org-id-abbrev-key nil
  "The settings `vulpea-db--org-id-abbrev-cache' was filled under.
A cons of `directory-abbrev-alist' and `abbreviated-home-dir'; when
either changes the cache is dropped, since both decide the spelling.")

(defun vulpea-db--org-id-abbreviate (path)
  "Return PATH as `abbreviate-file-name' would, cached per directory.

Everything `abbreviate-file-name' rewrites is a directory prefix, the
home directory or a `directory-abbrev-alist' entry, so a file's
abbreviation is its directory's abbreviation plus the basename.  Notes
cluster into a few hundred directories, so nearly every call is a
lookup and a `concat' instead of the regexp matching and, on some
systems, the case-sensitivity syscall `abbreviate-file-name' pays per
call: 100k paths take about 0.2 s this way and about 1 s the direct
way.  The string is identical either way, which matters because org
stores this spelling and looks it up again."
  (let ((key (cons directory-abbrev-alist
                   (bound-and-true-p abbreviated-home-dir))))
    (unless (equal key vulpea-db--org-id-abbrev-key)
      (clrhash vulpea-db--org-id-abbrev-cache)
      (setq vulpea-db--org-id-abbrev-key key)))
  (if-let* ((dir (file-name-directory path)))
      (concat (or (gethash dir vulpea-db--org-id-abbrev-cache)
                  (puthash dir (abbreviate-file-name dir)
                           vulpea-db--org-id-abbrev-cache))
              (file-name-nondirectory path))
    (abbreviate-file-name path)))

;;; Sharing `org-id-locations' with org's own scan
;;
;; `org-id-update-id-locations' collects the files to scan, sets
;; `org-id-locations' to nil, pushes an alist entry per scanned file
;; and converts the alist to a hash table at the end.  Anything that
;; waits during the scan (an encrypted file asking gpg, a remote file)
;; runs timers and process filters, and vulpea registers ids from
;; both.  Touching the variable then breaks one or the other: loading
;; it from disk while it is nil, or turning the alist into a hash
;; table, makes org push its next entries onto a hash table, which
;; fails the scan and every registration after it with "Wrong type
;; argument: listp" (vulpea#583); writing into the old table before
;; org resets it is simply lost.  So while the scan runs, vulpea's
;; changes wait in `vulpea-db--org-id-pending' and are applied as soon
;; as it returns.

(defvar vulpea-db--org-id-scanning nil
  "Non-nil while `org-id-update-id-locations' runs.
Bound by `vulpea-db--org-id-around-scan'.")

(defvar vulpea-db--org-id-pending nil
  "Changes to `org-id-locations' held during org's scan, newest first.
Each entry is (OP IDS . PATH), OP being `register' or `unregister',
as the function of that name received it.  They are applied in order
once the scan returns, see `vulpea-db--org-id-around-scan'.")

(defun vulpea-db--org-id-around-scan (orig &rest args)
  "Call ORIG with ARGS and defer vulpea's org-id work until it is done.
Around advice for `org-id-update-id-locations'.  Changes held during
the scan are applied right after it, also when it fails or is quit:
a scan that did not finish leaves its partial alist, which
`vulpea-db--org-id-prepare' converts."
  (if vulpea-db--org-id-scanning
      (apply orig args)
    (unwind-protect
        (let ((vulpea-db--org-id-scanning t))
          (apply orig args))
      (when (and vulpea-db--org-id-pending org-id-track-globally)
        (condition-case err
            (vulpea-db--org-id-prepare)
          (error
           (message "Vulpea: org-id registration failed: %s"
                    (error-message-string err))))))))

(advice-add 'org-id-update-id-locations :around
            #'vulpea-db--org-id-around-scan)

(defun vulpea-db--org-id-prepare ()
  "Make `org-id-locations' ready for writing, or return nil.

Returns nil while org scans for ids and owns the variable.  Otherwise
loads it when nil, converts an alist left by a scan that did not
finish (a quit or an error inside it), applies the changes held
during a scan, and returns non-nil."
  (unless vulpea-db--org-id-scanning
    (cond
     ((hash-table-p org-id-locations))
     (org-id-locations
      (setq org-id-locations (org-id-alist-to-hash org-id-locations)))
     (t (org-id-locations-load)))
    (when (hash-table-p org-id-locations)
      (when vulpea-db--org-id-pending
        (let ((pending (reverse vulpea-db--org-id-pending)))
          (setq vulpea-db--org-id-pending nil)
          (pcase-dolist (`(,op ,ids . ,path) pending)
            (if (eq op 'register)
                (vulpea-db--org-id-put ids path)
              (vulpea-db--org-id-remove ids path)))))
      t)))

(defun vulpea-db--org-id-put (ids path)
  "Write IDS at PATH into `org-id-locations', a hash table by now."
  (cond
   ((null org-id-files)
    (clrhash vulpea-db--org-id-files-seen))
   ((zerop (hash-table-count vulpea-db--org-id-files-seen))
    (dolist (file org-id-files)
      (puthash file t vulpea-db--org-id-files-seen))))
  (let ((afile (vulpea-db--org-id-abbreviate path)))
    (dolist (id ids)
      (puthash id afile org-id-locations))
    (unless (gethash afile vulpea-db--org-id-files-seen)
      (push afile org-id-files)
      (puthash afile t vulpea-db--org-id-files-seen))))

(defun vulpea-db--org-id-remove (ids path)
  "Drop IDS from `org-id-locations', a hash table by now, at PATH."
  (let ((afile (vulpea-db--org-id-abbreviate path)))
    (dolist (id ids)
      (when (equal (gethash id org-id-locations) afile)
        (remhash id org-id-locations)))))

(defun vulpea-db--unregister-id-locations (ids path)
  "Drop IDS from `org-id-locations' where they still point at PATH.

The counterpart of `vulpea-db--register-id-locations', for ids leaving
the database: a file that is no longer tracked, or ids a re-parse no
longer finds.  `org-id' has no removal function and never drops entries
by itself, so without this the id of a deleted note stays in the table,
naming a file that no longer exists.  Following a link to it still
reports an unknown id, because `org-id-find' falls back to
`org-id-update-id-locations' and retries; what is left behind is the
entry itself, written to `org-id-locations-file' and handed to any code
that reads `org-id-locations' directly.

An id whose registration names a different path is left alone.  That
happens when the note was refiled and the file now holding it has
already been indexed, so its registration is the correct one and
removing it would break a working link.  `org-id-files' is deliberately
not touched - it lists files to scan, and `org-id-update-id-locations'
already skips files that no longer exist.

While org scans for ids the change is held and applied once the scan
returns, see `vulpea-db--org-id-around-scan'."
  (when (and ids org-id-track-globally)
    (if (vulpea-db--org-id-prepare)
        (vulpea-db--org-id-remove ids path)
      (push (cons 'unregister (cons ids path)) vulpea-db--org-id-pending))))

(defun vulpea-db--register-id-locations (ids path)
  "Register note IDS at PATH with org-id, batched.

Equivalent to calling `org-id-add-location' for each ID, minus the
repeated path abbreviation and `org-id-files' scans that would do.
While org scans for ids the registration is held and applied once the
scan returns, see `vulpea-db--org-id-around-scan'."
  (when (and ids org-id-track-globally)
    (if (vulpea-db--org-id-prepare)
        (vulpea-db--org-id-put ids path)
      (push (cons 'register (cons ids path)) vulpea-db--org-id-pending))))

;;; Pending id claims
;;
;; A note cut from one file and pasted into another keeps its id, and
;; for a moment both files contain it on disk.  When the destination
;; is indexed first, its insert loses to the origin's row (inserts
;; are OR IGNORE) - recording the id as a pending claim is what keeps
;; the note from vanishing once the origin is indexed and its row
;; deleted (vulpea#469).

(defvar vulpea-db--claims-resolving nil
  "Paths currently being re-indexed to resolve a pending claim.
Guards `vulpea-db--resolve-released-ids' against re-entering the
same file when resolution itself releases ids.")

(defvar vulpea-db--deferred-claimants nil
  "Claimant paths whose re-index could not be triggered in place.
`vulpea-db--resolve-released-ids' pushes here when it runs inside a
transaction without the sync queue available - in the extraction
worker, or during a synchronous directory scan.  Whoever owns the
transaction flushes the list afterwards; a path that never gets
flushed still heals on the next scan, since its change-detection
row is already gone.")

(defun vulpea-db--resolve-released-ids (released-ids &optional releasing-path)
  "Re-index files holding a pending claim on one of RELEASED-IDS.

RELEASED-IDS were just deleted from the database - their file no
longer contains them.  A file that meanwhile parsed one of them and
lost the insert to the old owner (see `pending-claims' in
`vulpea-db--schema') can win the id now.  RELEASING-PATH, the
normalized path whose update released the ids, is never treated as
a claimant.

A claimant whose file no longer exists has its claims withdrawn
instead.  Otherwise its change-detection row is dropped, so every
detection path sees it as changed, and a re-index is triggered: via
the sync queue (forced) under `vulpea-db-autosync-mode',
synchronously when no transaction is open, and deferred to
`vulpea-db--deferred-claimants' otherwise."
  (let (claimants)
    (dolist (id released-ids)
      (dolist (claimant (vulpea-db--get-pending-claims id))
        (unless (or (equal claimant releasing-path)
                    (member claimant vulpea-db--claims-resolving))
          (cl-pushnew claimant claimants :test #'equal))))
    (dolist (claimant claimants)
      (if (not (file-exists-p claimant))
          (vulpea-db--delete-pending-claims claimant)
        (vulpea-db--delete-file-hash claimant)
        (cond
         ((and (bound-and-true-p vulpea-db-autosync-mode)
               (fboundp 'vulpea-db-sync--enqueue))
          (vulpea-db-sync--enqueue claimant 'force))
         ((zerop emacsql--transaction-level)
          (let ((vulpea-db--claims-resolving
                 (cons claimant vulpea-db--claims-resolving)))
            (vulpea-db-update-file claimant)))
         (t
          (cl-pushnew claimant vulpea-db--deferred-claimants
                      :test #'equal)))))))

(defun vulpea-db--id-difference (previous current)
  "Return the ids of PREVIOUS that are not in CURRENT, in PREVIOUS order.

Ids are compared with `equal' through a hash table of CURRENT, so the
cost is linear.  A membership scan per id (what `seq-difference' does)
is quadratic: re-indexing a file with 36k notes spent minutes here."
  (when previous
    (let ((seen (make-hash-table :test #'equal :size (length current))))
      (dolist (id current)
        (puthash id t seen))
      (seq-remove (lambda (id) (gethash id seen)) previous))))

(defvar vulpea-db--released-ids nil
  "Ids the last `vulpea-db--apply-parse-ctx' dropped from its file.

Set on every apply, to nil when the new parse kept every id.  Exists
for callers that pass SKIP-ORG-ID: the apply cannot unregister the
ids itself in a process without org-id state, so the extraction
worker let-binds this around the apply and ships the list to the
main process, which hands it to `vulpea-db--unregister-id-locations'.")

(defun vulpea-db--apply-parse-ctx (ctx &optional skip-org-id)
  "Write extraction results from CTX to the database.

CTX is a `vulpea-parse-ctx'.  Only its extracted data is required -
file node, heading nodes, hash, mtime, size, path; the AST may be
nil (extractor plugins, which do need the AST, are run against
whatever CTX carries).  This is the single write path shared by
synchronous updates and results arriving from the extraction worker.

Deletes the file's previous notes, inserts the new ones (honoring
`vulpea-db-note-index-filter-functions'), updates the stored file
hash, and registers note IDs with org-id - unless SKIP-ORG-ID is
non-nil, for callers that own no org-id state (the extraction
worker registers IDs in the main process instead).  The ids the
new parse no longer contains are left in `vulpea-db--released-ids'
for the same callers: they have to be unregistered where org-id
lives, and this function cannot reach it.

Stamps identity (:path, :level, :pos) onto every node plist before
anything runs, so extractor plugins observe the full identity on
note-data.

Returns number of notes written (file-level + headings)."
  (let* ((path (vulpea-parse-ctx-path ctx))
         (norm-path (vulpea-db-normalize-path path))
         (db (vulpea-db))
         (count 0)
         (ids nil)  ; Track IDs to register with org-id
         (previous-ids nil)
         (lost-ids nil)
         (t0 (current-time))
         (db-time 0))

    ;; Extractors receive note-data carrying full identity (:id :path
    ;; :level :pos - the plugin guide's contract): stamp :path onto
    ;; every node, :level/:pos onto the file-level one (headings carry
    ;; theirs from extraction).  Stamping here, after worker results
    ;; cross the process boundary, keeps streamed payloads small; the
    ;; writeback diff ignores identity fields
    ;; (`vulpea-db--extractor-persisted-fields').
    (when-let* ((file-data (vulpea-parse-ctx-file-node ctx)))
      (plist-put file-data :path path)
      (plist-put file-data :level 0)
      (plist-put file-data :pos 0))
    (dolist (heading-data (vulpea-parse-ctx-heading-nodes ctx))
      (plist-put heading-data :path path))

    (vulpea-db--with-transaction db
      ;; Ids stored for this file before the rewrite: whatever the new
      ;; parse no longer contains is released to pending claimants
      ;; after the transaction.
      (setq previous-ids (vulpea-db--get-file-note-ids path))

      ;; Delete existing notes from this file
      (vulpea-db--delete-file-notes path)

      ;; Collect the notes to write: file-level note first, then
      ;; headings in document order
      (let ((file-data (vulpea-parse-ctx-file-node ctx))
            (notes nil))
        (when (and (plist-get file-data :id)
                   (vulpea-db--note-allowed-p file-data path 0))
          (push file-data notes))
        (dolist (heading-data (vulpea-parse-ctx-heading-nodes ctx))
          (when (vulpea-db--note-allowed-p
                 heading-data path (plist-get heading-data :level))
            (push heading-data notes)))
        (setq notes (nreverse notes))
        (dolist (data notes)
          (when-let* ((id (plist-get data :id)))
            (push id ids)))
        (setq count (length notes))
        (setq lost-ids (vulpea-db--insert-notes-from-plists ctx path notes)))

      ;; Record pending claims: an id parsed here but owned by another
      ;; file was silently dropped by the OR IGNORE insert; the claim
      ;; is what keeps it recoverable once the owner releases the id
      ;; (vulpea#469).  Recording replaces this path's previous claims,
      ;; so they always reflect the latest parse.
      (vulpea-db--record-pending-claims path lost-ids)

      ;; Update file hash
      (vulpea-db--update-file-hash path
                                   (vulpea-parse-ctx-hash ctx)
                                   (vulpea-parse-ctx-mtime ctx)
                                   (vulpea-parse-ctx-size ctx)))
    (setq db-time (* 1000 (float-time (time-subtract (current-time) t0))))

    ;; Register all IDs with org-id so links can be followed
    (unless skip-org-id
      (vulpea-db--register-id-locations ids path))

    ;; Release ids the new parse no longer contains: a file with a
    ;; pending claim on one of them is re-indexed and wins it.
    (setq vulpea-db--released-ids (vulpea-db--id-difference previous-ids ids))
    (when-let* ((released vulpea-db--released-ids))
      (unless skip-org-id
        (vulpea-db--unregister-id-locations released path))
      (vulpea-db--resolve-released-ids released norm-path))

    ;; Accumulate db timing
    (when vulpea-db--timing-data
      (let ((db-entry (assoc 'db vulpea-db--timing-data)))
        (if db-entry
            (setcdr db-entry (+ (cdr db-entry) db-time))
          (push (cons 'db db-time) vulpea-db--timing-data))))

    ;; Announce after the transaction has committed, so listeners
    ;; reading the database see the new content.  In the extraction
    ;; worker's full-write mode this runs in the worker process, where
    ;; the hook is empty; the main process announces those results
    ;; when the written reply lands.  A batch of worker results holds
    ;; the announcement until the batch commits.
    (vulpea-db--announce-update path count)

    count))

(defconst vulpea-db--extractor-persisted-fields
  '(:title :properties :tags :aliases :meta :links :todo :priority
    :scheduled :deadline :closed :category :outline-path :attach-dir
    :file-title :title-source :category-source)
  "Note-data fields whose extractor-made changes are persisted.
When an extractor changes one of these in the note-data plist, the
change is written back to the notes row (and, for fields with a
normalized table, its rows) after all extractors have run.  Identity
fields (:id, :path, :level, :pos) are excluded - plugin tables hold
foreign keys against them.")

(defun vulpea-db--insert-notes-from-plists (ctx path notes)
  "Insert NOTES, a list of note-data plists, of the file at PATH.

CTX is the parse context containing AST and other metadata.  Each
plist carries its identity (:level and :pos).

All notes go in first, in one batch (`vulpea-db--insert-notes'), so
extractor tables can hold foreign keys against any of them.  Then
registered extractors run on each note in order, and any changes
they made to core note-data fields
\(`vulpea-db--extractor-persisted-fields') are persisted: the
materialized notes row is updated and the normalized tables (tags,
links, meta, properties) re-synced, so plugin contributions to core
fields behave exactly like extracted ones.  Costs nothing when no
extractors are registered.

Returns the ids of NOTES left with other files, see
`vulpea-db--insert-notes'."
  (let* ((modified-at (format-time-string "%Y-%m-%d %H:%M:%S"
                                          (vulpea-parse-ctx-mtime ctx)))
         (lost
	  (vulpea-db--insert-notes
	   (mapcar
	    (lambda (data)
              (let ((properties (plist-get data :properties)))
		(list :id (plist-get data :id)
                      :path path
                      :level (plist-get data :level)
                      :pos (plist-get data :pos)
                      :title (plist-get data :title)
                      :properties properties
                      :tags (plist-get data :tags)
                      :aliases (plist-get data :aliases)
                      :meta (plist-get data :meta)
                      :links (plist-get data :links)
                      :todo (plist-get data :todo)
                      :priority (plist-get data :priority)
                      :scheduled (plist-get data :scheduled)
                      :deadline (plist-get data :deadline)
                      :closed (plist-get data :closed)
                      :category (plist-get data :category)
                      :outline-path (plist-get data :outline-path)
                      :attach-dir (plist-get data :attach-dir)
                      :file-title (plist-get data :file-title)
                      :created-at (vulpea-db--extract-created-date properties)
                      :modified-at modified-at
                      :title-source (plist-get data :title-source)
                      :category-source (plist-get data :category-source))))
	    notes))))
    (when vulpea-db--extractors
      (dolist (data notes)
        (vulpea-db--run-note-extractors ctx data)))
    lost))

(defun vulpea-db--run-note-extractors (ctx data)
  "Run registered extractors on note DATA with CTX, persist their edits.
DATA is the note-data plist of a note already in the database; see
`vulpea-db--insert-notes-from-plists'."
  ;; Snapshot core fields first: extractors mutate DATA in place via
  ;; plist-put, so the diff must compare against copies.  The id is
  ;; snapshotted too - the writeback must target the note as inserted
  ;; even if an extractor rewrites :id in place
  (let* ((id (plist-get data :id))
         (created-at (vulpea-db--extract-created-date
                      (plist-get data :properties)))
         (before (mapcar (lambda (field)
                           (copy-tree (plist-get data field)))
                         vulpea-db--extractor-persisted-fields))
         (updated (vulpea-db--run-extractors ctx data))
         (changes nil))
    (cl-loop for field in vulpea-db--extractor-persisted-fields
             for old in before
             for new = (plist-get updated field)
             unless (equal old new)
             do (push (cons field new) changes))
    ;; created-at derives from :properties; keep it in step
    (when (assq :properties changes)
      (let ((new-created-at (vulpea-db--extract-created-date
                             (plist-get updated :properties))))
        (unless (equal new-created-at created-at)
          (push (cons :created-at new-created-at) changes))))
    (when changes
      (vulpea-db--update-note-fields id changes))))

;;; Provide

(provide 'vulpea-db-extract)
;;; vulpea-db-extract.el ends here
