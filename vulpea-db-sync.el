;;; vulpea-db-sync.el --- File watching and async updates -*- lexical-binding: t; -*-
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
;; This file is not part of GNU Emacs.
;;
;; Created: 16 Nov 2025
;;
;; URL: https://github.com/d12frosted/vulpea
;;
;; License: GPLv3
;;
;;; Commentary:
;;
;; File watching and async update system for Vulpea v2.
;;
;; This module provides:
;; - File watchers using filenotify
;; - Async update queue with batching
;; - Debouncing for rapid changes
;; - Idle timer processing
;; - Dual-mode support (async vs sync)
;;
;; Design:
;; - Non-blocking: UI never waits for database updates
;; - Handles external changes: git pulls, sync tools, etc.
;; - Batch processing: 100 file changes = 1 transaction
;; - Configurable delays and thresholds
;;
;;; Code:

(require 'filenotify)
(require 'seq)
(require 'vulpea-db)
(require 'vulpea-db-extract)
(require 'vulpea-db-query)
(require 'vulpea-db-worker)

;;; Customization

(defgroup vulpea-db-sync nil
  "File watching and synchronization for Vulpea."
  :group 'vulpea)

(defcustom vulpea-db-sync-batch-delay 0.01
  "Delay in seconds before processing batched updates.
After last file change, wait this long before updating database.
This allows batching multiple changes into single transaction."
  :type 'number
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-idle-delay 0.5
  "Idle delay in seconds for processing updates.
Process updates when Emacs has been idle for this duration."
  :type 'number
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-batch-size 100
  "Maximum number of files to process in single batch.
Limits memory usage and transaction size."
  :type 'integer
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-directories (list org-directory)
  "List of directories to watch for file changes.
Recursively watches these directories for .org files.
Defaults to `org-directory'.

The value is read when `vulpea-db-autosync-mode' starts its file
watchers: set it before enabling the mode.  While the mode is on,
change the list with `vulpea-db-sync-add-directory' and
`vulpea-db-sync-remove-directory', which apply the change to the
running watchers.  A plain `setq' does not reach them - files under
a directory added that way are never synced on save, even though
manual sync commands (which always read the current value) do see
them.  `vulpea-doctor' reports such a mismatch; toggling the mode
off and on applies the value."
  :type '(repeat directory)
  :group 'vulpea-db-sync)

(defun vulpea-db-sync-directory-of (&optional path)
  "Return the `vulpea-db-sync-directories' entry containing PATH.
PATH defaults to `default-directory'.  Symlinks are resolved on
both sides, so a directory reached through a symlinked path still
matches, and on Windows the comparison is case-insensitive - the
same rules `vulpea-db-sync-tracked-file-p' plays by, so a tracked
file always resolves to a corpus.  When corpora nest, the
innermost one wins.  Returns nil when PATH lies outside every sync
directory."
  (let ((path (file-name-as-directory
               (file-truename (or path default-directory))))
        (ignore-case (memq system-type '(windows-nt ms-dos cygwin)))
        (best nil)
        (best-length 0))
    (dolist (dir vulpea-db-sync-directories best)
      (let ((expanded (file-name-as-directory (file-truename dir))))
        (when (and (string-prefix-p expanded path ignore-case)
                   (> (length expanded) best-length))
          (setq best dir
                best-length (length expanded)))))))

(defcustom vulpea-db-sync-external-method 'auto
  "Method to use for detecting external file changes.

Possible values:
- `auto' - try fswatch first, fallback to polling
- `fswatch' - use only fswatch (error if not available)
- `poll' - use only polling
- nil - rely only on filenotify (unreliable for external changes)"
  :type '(choice (const :tag "Automatic (fswatch or poll)" auto)
          (const :tag "FSWatch only" fswatch)
          (const :tag "Polling only" poll)
          (const :tag "Filenotify only (unreliable)" nil))
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-fswatch-path-style 'auto
  "Path style to use when launching `fswatch' on Windows.

The available Windows builds of fswatch expect different directory
arguments.  The MSYS2/mingw build accepts native paths like
\"c:/notes\"; the Cygwin build (e.g. the one distributed via winget)
only accepts \"/cygdrive/c/notes\" and fails to watch native paths.

Possible values:
- `auto' - start with native paths and automatically switch to the
  Cygwin style if that build's path errors are detected at runtime
- `native' - always pass native paths (MSYS2/mingw build)
- `cygwin' - always pass `/cygdrive/' paths (Cygwin build)

Has no effect off Windows, where fswatch always receives native paths."
  :type '(choice (const :tag "Automatic" auto)
          (const :tag "Native (MSYS2/mingw)" native)
          (const :tag "Cygwin (/cygdrive/)" cygwin))
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-poll-interval 2
  "Interval in seconds for polling external changes.

Only used when `vulpea-db-sync-external-method' is `poll' or
`auto' (when fswatch is not available).

Each poll checks the modification time of every tracked file in
Emacs, which takes about half a second at 100k files.  Polls are skipped
while a sync is in progress, and after an expensive poll the next
one waits until ten times its cost has passed, so with a large
collection polls run less often than this.  Install fswatch for
large collections."
  :type 'number
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-root-check-interval 10
  "How often to check that sync directories are reachable, in seconds.

A directory on an external disk or a network mount can disappear
and come back while Emacs runs, and file watchers do not survive
that.  With `vulpea-db-autosync-mode' on, every entry of
`vulpea-db-sync-directories' is looked at this often, and one that
became reachable again is watched and re-indexed.  The check costs a
stat or two per directory; remote (TRAMP) directories are left out.

Set to nil to disable the check, for example when looking at a dead
network mount blocks Emacs.  A directory that comes back is then
picked up when the mode is toggled.  Changes to this variable apply
the next time the mode is enabled."
  :type '(choice (const :tag "Do not check" nil)
                 (number :tag "Seconds"))
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-progress-interval 100
  "Number of files to process before reporting progress.
When syncing a directory, report progress every N files.
Set to nil to disable progress reporting.
Set to a smaller value (e.g., 100) for more frequent updates,
or a larger value (e.g., 1000) for less frequent updates."
  :type '(choice (const :tag "Disabled" nil)
          (integer :tag "Report every N files"))
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-verbose t
  "Whether to report sync progress and completion in the echo area.

When non-nil, routine status messages are shown.  A sync of several
files (the scan on enable, `vulpea-db-sync-full-scan', a batch of
external changes) shows \"Vulpea: Syncing N files...\" when it
starts, progress when it is large, and a summary such as \"Vulpea:
Sync complete\" when it is done.  A sync of a single file, which is
what a save starts, shows neither, so the message of the command that
saved the file stays on screen.  Set to nil to silence routine status
messages altogether.

Errors and warnings are always shown regardless of this setting.
For low-level timing diagnostics see `vulpea-db-sync-debug'."
  :type 'boolean
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-scan-on-enable 'background
  "Whether to scan all files when enabling autosync mode.

This initial scan detects changes made while Emacs was closed (e.g.,
from git pulls, Dropbox sync, or external edits).  Without it, such
changes remain invisible until the files are touched again or
`vulpea-db-sync-full-scan' is run manually.

Options:
- `background': Scan in the background: files are listed by a
  subprocess and indexed from the sync queue, so enabling the mode
  returns at once.  The old name `async' means the same.
- `blocking': Scan synchronously: the database is up to date when
  `vulpea-db-autosync-mode' returns, re-indexing after a schema or
  settings change included, so init code right after it can query
  every note.  Files are indexed in the session, not by the
  extraction worker.
- nil: Skip initial scan (fast startup, manual sync when needed)

Set to nil for very large repositories (10000+ notes) if startup
processing causes lag, then run `vulpea-db-sync-full-scan' manually
after external changes.

Exception: when the database is empty (e.g. the very first
activation), a background scan is performed even when this is nil -
otherwise the database would stay empty with no indication why.

This is about when the startup scan runs, not which process parses;
that is `vulpea-db-async-extraction'."
  :type '(choice (const :tag "Background scan" background)
          (const :tag "Blocking scan (wait for completion)" blocking)
          (const :tag "Skip scan (fast startup)" nil)
          (const :tag "Background scan (old name)" async))
  :group 'vulpea-db-sync)

(defcustom vulpea-db-sync-reindex-on-dir-locals-change 'auto
  "Whether a dir-locals change force re-indexes the affected subtree.

Extraction output can depend on directory-local variables: the
`find-file' and `temp-buffer' parse methods apply `.dir-locals.el'
while parsing (only `single-temp-buffer' skips it), and an extractor
plugin may read dir-locals from the note's path.  For such setups,
editing a `.dir-locals.el' (or `.dir-locals-2.el') silently leaves
the database stale.  When this reaction is enabled, autosync watches
those files alongside org files: on a real content change (creation,
edit, deletion or rename - detected by content hash, so a mere touch
does not count) all org files under that directory are force
re-indexed, announced with a message.  The startup scan diffs the
stored hashes as well, so edits made while Emacs was closed are
picked up too.

Possible values:
- `auto' - react when extraction can see dir-locals:
  `vulpea-db-parse-method' is `find-file' or `temp-buffer', or a
  registered extractor declares :reads-dir-locals t
- t - always react
- nil - never react (hashes are still tracked, so enabling the
  reaction later diffs against the last tracked state)

Boundary: only dir-locals files can be watched.  Directory classes
defined from elisp via `dir-locals-set-class-variables' have no file
to watch; after changing those, re-index manually with
\\[universal-argument] \\[vulpea-db-sync-full-scan]."
  :type '(choice (const :tag "When extraction depends on dir-locals" auto)
          (const :tag "Always" t)
          (const :tag "Never" nil))
  :group 'vulpea-db-sync)

;;; Variables

(defvar vulpea-db-sync--watchers nil
  "Alist of (path . descriptor) for active file watchers.")

(defvar vulpea-db-sync--queue nil
  "Queue of files pending database update.
Each entry is (path . timestamp).")

(defvar vulpea-db-sync--queue-tail nil
  "Tail pointer for the pending queue list.")

(defvar vulpea-db-sync--queue-set (make-hash-table :test 'equal)
  "Hash table tracking files already queued.")

(defvar vulpea-db-sync--force-set (make-hash-table :test 'equal)
  "Queued paths marked for forced re-indexing.

Forced entries bypass change detection and the unchanged-content
shortcuts: they exist for parser or settings changes, where file
content is identical but extraction output is not.")

(defvar vulpea-db-sync--saved-stamps (make-hash-table :test 'equal)
  "Stamps of notes queued by a save in this Emacs, PATH to (MTIME . SIZE).

`vulpea-db-sync--after-save' queues a saved note right away; the
watchers report the same save later (fswatch only after its latency,
see `vulpea-db-sync--fswatch-latency-args').  An event for a file
whose stamp still equals the recorded one describes content that is
already queued or indexed, so `vulpea-db-sync--enqueue-change' drops
it instead of having the worker parse the file again.")

(defvar vulpea-db-sync--timer nil
  "Timer for processing batched updates.")

(defvar vulpea-db-sync--last-enqueue 0
  "When a file was last added to the queue, as a float time.")

(defvar vulpea-db-sync--idle-timer nil
  "Idle timer for processing updates.")

(defvar vulpea-db-sync--processing nil
  "Non-nil when currently processing updates.")

(defvar vulpea-db-sync--fswatch-process nil
  "Process handle for fswatch external monitoring.")

(defvar vulpea-db-sync--fswatch-restart-timer nil
  "Timer for the delayed fswatch respawn scheduled by the sentinel.
Tracked so that stopping external monitoring can cancel a restart
that is already in flight.")

(defvar vulpea-db-sync--fswatch-buffer ""
  "Buffer for incomplete fswatch output lines.")

(defvar vulpea-db-sync--fswatch-effective-style nil
  "Auto-detected fswatch path style: `native', `cygwin', or nil.

Set when `vulpea-db-sync-fswatch-path-style' is `auto' and the Cygwin
build of fswatch is detected at runtime.  Reset when external
monitoring stops.")

(defvar vulpea-db-sync--fswatch-seen-valid-event nil
  "Non-nil once fswatch has reported a valid watched-path event.

Guards auto-detection so a watcher that is already working is never
switched to a different path style by a stray error.")

(defvar vulpea-db-sync--fswatch-restart-delay 2
  "Seconds the sentinel waits before it restarts a dead fswatch.")

(defconst vulpea-db-sync--fswatch-min-uptime 60
  "Seconds fswatch has to stay up for its start to count as working.

A process that dies sooner is a failed start (see
`vulpea-db-sync--fswatch-failed-starts').  The time is generous
because on a large collection fswatch can take a while to register
its watches, and that is where it runs into system limits.")

(defconst vulpea-db-sync--fswatch-max-failed-starts 3
  "Failed fswatch starts in a row after which it is given up on.")

(defvar vulpea-db-sync--fswatch-started-at nil
  "Time the current fswatch process was started, as a float.")

(defvar vulpea-db-sync--fswatch-failed-starts 0
  "Number of fswatch processes in a row that died right after starting.

An fswatch that rejects its arguments or cannot run in this
environment dies the same way on every restart.  Reset by a process
that stays up for `vulpea-db-sync--fswatch-min-uptime' and by a
start that is not a restart by the sentinel.")

(defvar vulpea-db-sync--fswatch-complaint nil
  "First line the current fswatch process printed that is not an event.

fswatch explains on its output why it exits (\"Invalid value: 0.1\");
the exit code alone says nothing.  The first line is the one that
names the problem: an unknown option is followed by the usage text.")

(defvar vulpea-db-sync--fswatch-failure nil
  "Why fswatch was given up on, or nil when it was not.

Set after `vulpea-db-sync--fswatch-max-failed-starts' failed starts
in a row, when the sentinel stops restarting it.  Cleared when
fswatch is started anew and when external monitoring stops.")

(defvar vulpea-db-sync--root-timer nil
  "Timer for `vulpea-db-sync--check-roots', when autosync is on.")

(defvar vulpea-db-sync--root-devices nil
  "Alist of sync directories and the device each was last seen on.
Keys are entries of `vulpea-db-sync-directories'.  The value is what
`vulpea-db-sync--root-device' returned, nil for an unreachable
directory.")

(defvar vulpea-db-sync--reported-roots nil
  "Sync directories already reported as unreachable.
Keeps restarts and periodic checks from repeating the warning.  An
entry goes away when its directory is reachable again.")

(defvar vulpea-db-sync--incomplete-roots nil
  "Directories the last listing could not read in full.
Expanded names, set by `vulpea-db-sync--scan-files-async'.")

(defvar vulpea-db-sync--complained-roots nil
  "Directories whose failing listing was already reported.")

(defvar vulpea-db-sync--poll-timer nil
  "Timer for polling-based external monitoring.")

(defvar vulpea-db-sync--poll-scan-in-progress nil
  "Non-nil when an async poll scan subprocess is running.")

(defconst vulpea-db-sync--poll-max-share 0.1
  "Largest share of the main thread's time polling may take.
A poll stats every tracked file on the main thread, half a second
at 100k files; the next poll waits until the last one's cost is
this share of the time since it started.")

(defvar vulpea-db-sync--poll-not-before 0
  "Time (as `float-time') before which poll ticks are skipped.
Set from the cost of the last poll, see
`vulpea-db-sync--poll-max-share'.")

(defvar vulpea-db-sync--poll-cost nil
  "Seconds the last poll spent comparing files, or nil.")

(defvar vulpea-db-sync--poll-baseline nil
  "Non-nil until the first poll after polling started has run.
Holds the `float-time' polling started at.  That poll records the
state of the collection instead of diffing it, and only queues the
files modified since then.")

(defvar vulpea-db-sync--file-attributes (make-hash-table :test 'equal)
  "Modification times of tracked files, for external change detection.
Keyed by path; filled and compared by the polling backend.")

(defvar vulpea-db-sync--queue-total 0
  "Total number of files queued for async processing.
Set when async processing starts, used for progress reporting.")

(defvar vulpea-db-sync--processed-total 0
  "Total number of files processed in current async batch.
Reset when async processing completes.")

(defvar vulpea-db-sync--updated-total 0
  "Total number of files actually updated in current async batch.
Reset when async processing completes.")

(defvar vulpea-db-sync--failed-total 0
  "Total number of files that failed to index in current async batch.
Reset when async processing completes.")

(defvar vulpea-db-sync--sync-start-time nil
  "Start time of current sync phase.")

(defvar vulpea-db-sync--async-dispatched 0
  "Files sent to the extraction worker and not yet completed.")

(defvar vulpea-db-sync--async-applied 0
  "Files the worker completed with new data in the current burst.")

(defvar vulpea-db-sync--async-unchanged 0
  "Files the worker completed without changes in the current burst.")

(defvar vulpea-db-sync--async-failed 0
  "Files neither the worker nor the session could index in this burst.")

(defvar vulpea-db-sync--async-start-time nil
  "Start time of the current background extraction burst.")

(defvar vulpea-db-sync--async-completed 0
  "Total completions (any terminal status) in the current burst.")

(defvar vulpea-db-sync--announced nil
  "Non-nil after the sync-start message was shown for this burst.
Prevents the Syncing-N-files announcement from re-firing on
every batch while all work is dispatched to the worker (the legacy
processed counter only moves for synchronously processed files).

Completion summaries are shown only while this is set, so a sync
that was never announced (one file, as after a save) ends silently.
Cleared once both the queue and the worker are done with the burst.")

(defvar vulpea-db-sync--not-indexed (make-hash-table :test 'equal)
  "Paths the current sync failed to index, in the session or the worker.
A path leaves the table when a later try succeeds.  What is left at
the end of the sync goes into one warning, see
`vulpea-db-sync--warn-not-indexed'.")

(defvar vulpea-db-sync--hold-warning nil
  "Non-nil while the warning about failed files has to wait.
Bound by `vulpea-db-sync--with-one-warning'.")

(defcustom vulpea-db-sync-debug nil
  "When non-nil, log timing information for sync operations."
  :type 'boolean
  :group 'vulpea-db-sync)

;;; Mode

(defmacro vulpea-db-sync--with-one-warning (&rest body)
  "Run BODY, then warn once about all the files it failed to index.
For work done in several passes, such as one per sync directory.  When
an announced sync is still going on, its end gives the warning.  Calls
nest: the outermost one warns.  When BODY exits early (a quit, a locked
database) the files are forgotten, so a later sync does not report
them."
  (declare (indent 0) (debug t))
  (let ((finished (make-symbol "finished")))
    `(let ((,finished nil))
       (unwind-protect
           (prog1 (let ((vulpea-db-sync--hold-warning t))
                    ,@body)
             (setq ,finished t))
         (unless (or vulpea-db-sync--hold-warning
                     vulpea-db-sync--announced)
           (if ,finished
               (vulpea-db-sync--warn-not-indexed)
             (clrhash vulpea-db-sync--not-indexed)))))))

;;;###autoload
(define-minor-mode vulpea-db-autosync-mode
  "Toggle automatic database synchronization.

When enabled:
- Watch org files for changes
- Update database asynchronously
- Batch multiple changes
- Process during idle time

When disabled:
- Stop all file watchers
- Clear update queue
- Updates must be triggered manually"
  :global t
  :group 'vulpea-db-sync
  (if vulpea-db-autosync-mode
      (vulpea-db-sync--with-one-warning
        (vulpea-db-sync--start))
    (vulpea-db-sync--stop)))

;;; Utilities

(defun vulpea-db-sync--message (format-string &rest args)
  "Display a status message when `vulpea-db-sync-verbose' is non-nil.
FORMAT-STRING and ARGS are passed to `message'.  Use this for routine
progress and completion reports; use `message' directly for errors and
warnings that should always be shown."
  (when vulpea-db-sync-verbose
    (apply #'message format-string args)))

(defun vulpea-db-sync--normalize-directory (dir)
  "Return the canonical form of DIR for `vulpea-db-sync-directories'.

Expanded, with a trailing slash, and canonicalized the way every
database path is (see `vulpea-db-normalize-path'), so entries
compare reliably against each other and against indexed paths."
  (vulpea-db-normalize-path
   (file-name-as-directory (expand-file-name dir))))

(defun vulpea-db-sync--same-directory-p (a b)
  "Return non-nil when A and B name the same directory.

Both are compared in normalized form (see
`vulpea-db-sync--normalize-directory'), so different spellings of
one directory - relative, abbreviated, with or without a trailing
slash - still match.  On Windows the comparison is
case-insensitive, mirroring `vulpea-db-sync-tracked-file-p'."
  (eq t (compare-strings
         (vulpea-db-sync--normalize-directory a) nil nil
         (vulpea-db-sync--normalize-directory b) nil nil
         (memq system-type '(windows-nt ms-dos cygwin)))))

(defun vulpea-db-sync--under-directory-p (path dir)
  "Return non-nil when PATH lies under directory DIR.

DIR must carry a trailing slash.  The comparison is textual - no
symlink resolution - and case-insensitive on Windows, like
`vulpea-db-sync-tracked-file-p'."
  (string-prefix-p dir path
                   (memq system-type '(windows-nt ms-dos cygwin))))

;;; Sync Roots
;;
;; An entry of `vulpea-db-sync-directories' may be missing: a typo, an
;; unplugged disk, a network mount that is down.  Such a root is
;; reported once and skipped, and the others work as usual.  File
;; watchers do not survive an unmount, so a timer looks at the roots
;; and picks up the ones that came back.

(defun vulpea-db-sync--reachable-p (dir)
  "Return non-nil when DIR is a directory whose files can be listed."
  (let ((dir (expand-file-name dir)))
    (and (file-accessible-directory-p dir)
         (file-readable-p dir))))

(defun vulpea-db-sync--reachable-roots (&optional again)
  "Return the reachable entries of `vulpea-db-sync-directories'.

The others are reported in one warning, unless they already were.
With AGAIN non-nil they are reported regardless."
  (let (reachable missing)
    (dolist (dir vulpea-db-sync-directories)
      (if (vulpea-db-sync--reachable-p dir)
          (progn
            (setq vulpea-db-sync--reported-roots
                  (delete dir vulpea-db-sync--reported-roots))
            (push dir reachable))
        (when (or again (not (member dir vulpea-db-sync--reported-roots)))
          (push dir missing))
        (cl-pushnew dir vulpea-db-sync--reported-roots :test #'equal)))
    (when missing
      (display-warning 'vulpea
                       (format "Skipping unreachable sync directories: %s"
                               (string-join (nreverse missing) ", "))
                       :warning))
    (nreverse reachable)))

(defun vulpea-db-sync--root-device (dir)
  "Return the device number of DIR, or nil when DIR is unreachable.

An unmounted volume may leave an empty directory behind (common on
Linux), so being there is not enough to tell that DIR is the same
directory as before.  Mounting or unmounting changes the device."
  (when (vulpea-db-sync--reachable-p dir)
    (or (file-attribute-device-number
         (file-attributes (file-truename dir)))
        t)))

(defun vulpea-db-sync--start-root-check ()
  "Remember where sync directories are and start checking them."
  (setq vulpea-db-sync--root-devices nil)
  (when vulpea-db-sync--root-timer
    (cancel-timer vulpea-db-sync--root-timer)
    (setq vulpea-db-sync--root-timer nil))
  (when vulpea-db-sync-root-check-interval
    (vulpea-db-sync--update-root-devices)
    (setq vulpea-db-sync--root-timer
          (run-with-timer vulpea-db-sync-root-check-interval
                          vulpea-db-sync-root-check-interval
                          #'vulpea-db-sync--check-roots))))

(defun vulpea-db-sync--update-root-devices ()
  "Update `vulpea-db-sync--root-devices' and return what came back.

The result lists the sync directories that are reachable now and
were unreachable, or on another device, when last looked at.  A
directory seen for the first time is only remembered.  Relative
entries are left out: a timer runs in whatever buffer is current."
  (let (devices returned)
    (dolist (dir vulpea-db-sync-directories)
      (when (and (file-name-absolute-p dir)
                 (not (file-remote-p dir)))
        (let ((known (assoc dir vulpea-db-sync--root-devices))
              (device (vulpea-db-sync--root-device dir)))
          (push (cons dir device) devices)
          (when (and known device (not (equal device (cdr known))))
            (push dir returned)))))
    (setq vulpea-db-sync--root-devices (nreverse devices))
    (nreverse returned)))

(defun vulpea-db-sync--check-roots ()
  "Report sync directories that disappeared, pick up those that returned.
Waits for the next turn while a directory listing is running."
  (unless (process-live-p (get-process "vulpea-scan"))
    (let ((returned (vulpea-db-sync--update-root-devices)))
      (when (seq-some (lambda (entry)
                        (and (null (cdr entry))
                             (not (member (car entry)
                                          vulpea-db-sync--reported-roots))))
                      vulpea-db-sync--root-devices)
        (vulpea-db-sync--reachable-roots))
      (when returned
        (setq vulpea-db-sync--reported-roots
              (seq-difference vulpea-db-sync--reported-roots returned))
        (vulpea-db-sync--message
         "Vulpea: %s appeared or its volume changed, looking for changes..."
         (mapconcat #'abbreviate-file-name returned ", "))
        (vulpea-db-sync--rewatch-roots returned)
        (vulpea-db-sync--rescan-roots returned)))))

(defun vulpea-db-sync--rewatch-roots (dirs)
  "Watch DIRS again, sync directories that became reachable."
  (cond
   ((or vulpea-db-sync--fswatch-process
        vulpea-db-sync--fswatch-restart-timer)
    (vulpea-db-sync--restart-fswatch))
   (t
    ;; With every directory missing at start no backend is running
    (unless (or vulpea-db-sync--watchers vulpea-db-sync--poll-timer)
      (vulpea-db-sync--setup-external-monitoring))
    (unless vulpea-db-sync--fswatch-process
      (let ((returned (mapcar #'vulpea-db-sync--normalize-directory dirs)))
        ;; Watches left from before belong to what was there then
        (mapc #'vulpea-db-sync--unwatch-root returned)
        ;; That dropped the watches of roots nested under DIRS as well
        (dolist (dir vulpea-db-sync-directories)
          (let ((root (vulpea-db-sync--normalize-directory dir)))
            (when (seq-some (lambda (parent)
                              (vulpea-db-sync--under-directory-p root parent))
                            returned)
              (vulpea-db-sync--watch-root dir)))))))))

(defun vulpea-db-sync--rescan-roots (dirs)
  "Index what changed under DIRS while they were away.

The listing runs in the background, as in the startup scan.  Rows of
deleted files are removed only under a directory that has files: an
empty one may be a mount point whose volume is gone."
  (vulpea-db-sync--scan-files-async
   dirs
   (lambda (files)
     (when vulpea-db-autosync-mode
       ;; A directory may have been removed from the list meanwhile
       (unless (seq-every-p (lambda (dir)
                              (member dir vulpea-db-sync-directories))
                            dirs)
         (setq dirs (seq-intersection dirs vulpea-db-sync-directories)
               files (seq-filter #'vulpea-db-sync-tracked-file-p files)))
       (dolist (dir dirs)
         (let ((root (vulpea-db-sync--normalize-directory dir)))
           (when (seq-some (lambda (file)
                             (vulpea-db-sync--under-directory-p file root))
                           files)
             (vulpea-db-sync--cleanup-deleted-files-using files root))))
       (condition-case err
           (vulpea-db-sync--check-dir-locals files)
         (error
          (message "Vulpea: dir-locals check failed: %s"
                   (error-message-string err))))
       (dolist (file files)
         (vulpea-db-sync--enqueue file))))))

(defun vulpea-db-sync--announce-emptied-roots (removed tracked)
  "Announce sync directories that lost all of their database entries.

REMOVED lists the paths removed from the database and TRACKED the
paths it had before.  Returns the members of REMOVED that are not
covered by an announcement.

This is a plain `message', not subject to `vulpea-db-sync-verbose':
every note of a directory leaving the database usually means that a
disk is not there."
  (when removed
    (let ((gone (make-hash-table :test 'equal :size (length removed))))
      (dolist (path removed)
        (puthash path t gone))
      (dolist (dir vulpea-db-sync-directories)
        (let* ((root (vulpea-db-sync--normalize-directory dir))
               (under-p (lambda (path)
                          (vulpea-db-sync--under-directory-p path root)))
               (lost (seq-filter under-p removed)))
          (when (and lost
                     (seq-every-p (lambda (path)
                                    (or (gethash path gone)
                                        (not (funcall under-p path))))
                                  tracked))
            (message "Vulpea: Removed all %d file%s under %s from database (%s)"
                     (length lost) (if (cdr lost) "s" "")
                     (abbreviate-file-name root)
                     (if (vulpea-db-sync--reachable-p dir)
                         "none left on disk"
                       "directory is unreachable"))
            (setq removed (seq-remove under-p removed)))))))
  removed)

(defun vulpea-db-sync--report-deleted (deleted tracked)
  "Report that DELETED paths were removed from the database.
TRACKED lists the paths it had before."
  (when-let* ((rest (vulpea-db-sync--announce-emptied-roots deleted tracked)))
    (vulpea-db-sync--message "Vulpea: Removed %d deleted file%s from database"
                             (length rest) (if (cdr rest) "s" ""))))

;;; Core Functions

(defun vulpea-db-sync--effective-scan-mode ()
  "Return scan mode to use during autosync activation.

Returns `vulpea-db-sync-scan-on-enable', with its old name `async'
read as `background', except when the database is empty: then
`background' is returned regardless of the setting, so the very
first activation populates the database without requiring a manual
`vulpea-db-sync-full-scan'."
  (cond
   ((eq vulpea-db-sync-scan-on-enable 'async) 'background)
   (vulpea-db-sync-scan-on-enable)
   ((= (vulpea-db-count-notes) 0)
    (vulpea-db-sync--message
     "Vulpea: database is empty, scanning all files...")
    'background)))

(defvar vulpea-db-sync--blocking nil
  "Non-nil while a blocking autosync start indexes its directories.
`vulpea-db-sync-update-directory' then indexes in the session instead
of queueing, since autosync is already on and would otherwise make
the \"blocking\" scan a background one.")

(defun vulpea-db-sync--start ()
  "Start file watching and async update.

Optionally performs initial scan based on
`vulpea-db-sync-scan-on-enable' (a background scan is forced when the
database is empty, see `vulpea-db-sync--effective-scan-mode').

When `vulpea-db-sync-scan-on-enable' is `background', this function
returns immediately without blocking.  File listing, cleanup of
deleted files, and enqueueing are all performed asynchronously via
a subprocess.  The `blocking' mode still scans synchronously."
  (let ((t-total (current-time))
        (scan-mode (vulpea-db-sync--effective-scan-mode))
        roots
        t-phase)

    ;; Kill stale scan subprocess from previous activation
    (vulpea-db-sync--cancel-scan)

    ;; An earlier activation may have warned about other directories
    (setq vulpea-db-sync--reported-roots nil
          vulpea-db-sync--complained-roots nil
          roots (vulpea-db-sync--reachable-roots))
    (vulpea-db-sync--start-root-check)

    ;; Start idle timer immediately (so queue is ready to process)
    (unless vulpea-db-sync--idle-timer
      (setq vulpea-db-sync--idle-timer
            (run-with-idle-timer vulpea-db-sync-idle-delay t
                                 #'vulpea-db-sync--process-queue)))

    ;; Track background extraction completions for progress reporting
    (add-hook 'vulpea-db-worker-done-functions
              #'vulpea-db-sync--worker-done)

    ;; Saves made in this Emacs are queued as they happen instead of
    ;; when a watcher reports them
    (add-hook 'after-save-hook #'vulpea-db-sync--after-save)

    ;; Start the worker once Emacs is idle, so the first change of the
    ;; session does not wait for it to start
    (vulpea-db-worker-schedule-prestart)

    ;; Start external monitoring (fswatch is async, no blocking)
    (setq t-phase (current-time))
    (vulpea-db-sync--setup-external-monitoring)
    (when vulpea-db-sync-debug
      (message "[vulpea-sync] setup-external-monitoring: %.0fms"
               (* 1000 (float-time (time-subtract (current-time) t-phase)))))

    ;; Start watching directories via filenotify unless fswatch is
    ;; active.  When fswatch is running it already monitors the
    ;; filesystem for all changes, making filenotify redundant.
    ;; In-Emacs saves are queued by the save hook above, without
    ;; waiting for either.  Programmatic changes (vulpea-create,
    ;; vulpea-utils-with-note-sync) call vulpea-db-update-file
    ;; directly and never rely on filenotify.
    (setq t-phase (current-time))
    (let ((watcher-count 0))
      (if vulpea-db-sync--fswatch-process
          (when vulpea-db-sync-debug
            (message "[vulpea-sync] watch-directory: skipped (fswatch active)"))
        (when vulpea-db-sync-directories
          (mapc #'vulpea-db-sync--watch-root roots)
          (setq watcher-count (length vulpea-db-sync--watchers)))
        (when vulpea-db-sync-debug
          (message "[vulpea-sync] watch-directory: %.0fms (%d watchers)"
                   (* 1000 (float-time (time-subtract (current-time) t-phase)))
                   watcher-count))))

    ;; Initial scan and cleanup based on configuration
    (if (and scan-mode vulpea-db-sync-directories)
        (pcase scan-mode
          ('background
           ;; Use subprocess to list files, then cleanup + enqueue
           (when vulpea-db-sync-debug
             (message "[vulpea-sync] launching background scan subprocess..."))
           (let ((scan-start (current-time)))
             (vulpea-db-sync--scan-files-async
              vulpea-db-sync-directories
              (lambda (files)
                ;; Guard: skip if autosync was disabled while
                ;; subprocess was running
                (when vulpea-db-autosync-mode
                  (when vulpea-db-sync-debug
                    (message "[vulpea-sync] background scan found %d files in %.0fms"
                             (length files)
                             (* 1000 (float-time (time-subtract (current-time) scan-start)))))
                  ;; Cleanup: remove DB entries not in the file list
                  (let ((cleanup-start (current-time)))
                    (vulpea-db-sync--cleanup-deleted-files-using files)
                    (when vulpea-db-sync-debug
                      (message "[vulpea-sync] async cleanup: %.0fms"
                               (* 1000 (float-time (time-subtract (current-time) cleanup-start))))))
                  ;; Diff dir-locals hashes so edits made while Emacs
                  ;; was closed re-index their subtree (force marks
                  ;; land before the plain enqueue below, which then
                  ;; deduplicates against them).  Errors are contained:
                  ;; the auxiliary check must never cost the primary
                  ;; sync its enqueue loop below
                  (let ((dir-locals-start (current-time)))
                    (condition-case err
                        (vulpea-db-sync--check-dir-locals files)
                      (error
                       (message "Vulpea: dir-locals check failed: %s"
                                (error-message-string err))))
                    (when vulpea-db-sync-debug
                      (message "[vulpea-sync] dir-locals check: %.0fms"
                               (* 1000 (float-time (time-subtract (current-time) dir-locals-start))))))
                  ;; Enqueue all found files for change detection
                  (let ((enqueue-start (current-time)))
                    (dolist (file files)
                      (vulpea-db-sync--enqueue file))
                    (when vulpea-db-sync-debug
                      (message "[vulpea-sync] async enqueue: %.0fms (%d files)"
                               (* 1000 (float-time (time-subtract (current-time) enqueue-start)))
                               (length files)))))))))
          ('blocking
           ;; Scan synchronously (blocks Emacs)
           (setq t-phase (current-time))
           (vulpea-db-sync--cleanup-deleted-files)
           (when vulpea-db-sync-debug
             (message "[vulpea-sync] cleanup-deleted-files: %.0fms"
                      (* 1000 (float-time (time-subtract (current-time) t-phase)))))
           ;; Diff dir-locals hashes before the smart scan: a changed
           ;; subtree is then force re-indexed once and skipped as
           ;; unchanged by the scan below.  Errors are contained so the
           ;; scan itself cannot be lost to the auxiliary check
           (condition-case err
               (vulpea-db-sync--check-dir-locals
                (mapcan #'vulpea-db-sync--list-org-files roots))
             (error
              (message "Vulpea: dir-locals check failed: %s"
                       (error-message-string err))))
           (setq t-phase (current-time))
           (let ((vulpea-db-sync--blocking t))
             (dolist (dir roots)
               (vulpea-db-sync-update-directory dir)))
           (when vulpea-db-sync-debug
             (message "[vulpea-sync] blocking-scan: %.0fms"
                      (* 1000 (float-time (time-subtract (current-time) t-phase)))))))
      ;; No scan requested, but still cleanup deleted files
      (setq t-phase (current-time))
      (vulpea-db-sync--cleanup-deleted-files)
      (when vulpea-db-sync-debug
        (message "[vulpea-sync] cleanup-deleted-files: %.0fms"
                 (* 1000 (float-time (time-subtract (current-time) t-phase))))))

    ;; If schema was rebuilt, extraction settings changed, the parser
    ;; epoch changed, or a plugin migrated its schema, trigger forced
    ;; re-index
    (when (or vulpea-db--schema-rebuilt
              vulpea-db--settings-changed
              vulpea-db--parser-changed
              vulpea-db--plugin-schema-changed)
      (let ((reason (cond
                     (vulpea-db--schema-rebuilt "Schema upgraded")
                     (vulpea-db--settings-changed "Extraction settings changed")
                     (vulpea-db--parser-changed "Parser updated")
                     (vulpea-db--plugin-schema-changed "Plugin schema updated"))))
        (setq vulpea-db--schema-rebuilt nil)
        (setq vulpea-db--settings-changed nil)
        (setq vulpea-db--parser-changed nil)
        (setq vulpea-db--plugin-schema-changed nil)
        (vulpea-db-sync--message "Vulpea: %s, re-indexing all files..." reason)
        ;; A blocking start promises a current database on return,
        ;; migrations included
        (let ((vulpea-db-sync--blocking (eq scan-mode 'blocking)))
          (dolist (dir roots)
            (vulpea-db-sync-update-directory dir 'force)))))

    (when vulpea-db-sync-debug
      (message "[vulpea-sync] start complete: %.0fms total (sync portion)"
               (* 1000 (float-time (time-subtract (current-time) t-total)))))))

(defun vulpea-db-sync--stop ()
  "Stop file watching and clear queue."
  (remove-hook 'after-save-hook #'vulpea-db-sync--after-save)
  (clrhash vulpea-db-sync--saved-stamps)

  ;; Remove all watchers.  A watch whose directory was deleted or
  ;; unmounted has a dead descriptor and removal can signal; one
  ;; stale watch must not abort the rest.
  (dolist (entry vulpea-db-sync--watchers)
    (ignore-errors (file-notify-rm-watch (cdr entry))))
  (setq vulpea-db-sync--watchers nil)

  ;; Stop background scan subprocess if running
  (vulpea-db-sync--cancel-scan)

  ;; Stop looking for directories that come back
  (when vulpea-db-sync--root-timer
    (cancel-timer vulpea-db-sync--root-timer)
    (setq vulpea-db-sync--root-timer nil))
  (setq vulpea-db-sync--root-devices nil
        vulpea-db-sync--reported-roots nil
        vulpea-db-sync--complained-roots nil)

  ;; Stop the extraction worker
  (remove-hook 'vulpea-db-worker-done-functions
               #'vulpea-db-sync--worker-done)
  (setq vulpea-db-sync--async-dispatched 0
        vulpea-db-sync--async-applied 0
        vulpea-db-sync--async-unchanged 0
        vulpea-db-sync--async-failed 0
        vulpea-db-sync--async-completed 0
        vulpea-db-sync--async-start-time nil
        vulpea-db-sync--announced nil)
  (vulpea-db-worker-stop)

  ;; Stop external monitoring
  (vulpea-db-sync--stop-external-monitoring)

  ;; Cancel timers
  (when vulpea-db-sync--timer
    (cancel-timer vulpea-db-sync--timer)
    (setq vulpea-db-sync--timer nil))
  (when vulpea-db-sync--idle-timer
    (cancel-timer vulpea-db-sync--idle-timer)
    (setq vulpea-db-sync--idle-timer nil))

  ;; Clear queue, ending the run it held
  (setq vulpea-db-sync--queue nil
        vulpea-db-sync--queue-tail nil)
  (vulpea-db-sync--end-run)
  (clrhash vulpea-db-sync--force-set))

(defun vulpea-db-sync--watch-directory (dir &optional rootp)
  "Watch DIR and all subdirectories for org file change.

Symlinked directories are refused: recursing through them can loop
back into an ancestor.  With ROOTP non-nil DIR is a
`vulpea-db-sync-directories' entry and may itself be a symlink (a
Termux storage link, an iCloud or Dropbox path): it is resolved with
`file-truename' and the watch lands on the target, because
`file-notify-add-watch' does not follow symlinks (inotify runs with
dont-follow), so watching the link itself would observe nothing.
Events from such a watch arrive spelled under the truename;
`vulpea-db-sync--configured-path' re-spells them under the
configured name before they reach the database."
  (when (and dir rootp)
    ;; A trailing slash hides the link from `file-symlink-p' (the
    ;; slash resolves it), and configured entries commonly carry one
    (let ((bare (directory-file-name (expand-file-name dir))))
      (when (file-symlink-p bare)
        (setq dir (file-truename bare)))))
  (when (and dir (file-directory-p dir) (not (file-symlink-p dir)))
    (unless (assoc dir vulpea-db-sync--watchers)
      (let ((descriptor (file-notify-add-watch
                         dir
                         '(change)
                         #'vulpea-db-sync--file-notify-callback)))
        (push (cons dir descriptor) vulpea-db-sync--watchers)))

    ;; Recursively watch subdirectories
    (dolist (subdir (directory-files dir t "\\`[^.]" t))
      (when (and (file-directory-p subdir)
                 (not (file-symlink-p subdir))
                 (not (string-match-p "/\\.git/" subdir))
                 (vulpea-db-sync--reachable-p subdir))
        (vulpea-db-sync--watch-directory subdir)))))

(defun vulpea-db-sync--watch-root (dir)
  "Watch the sync directory DIR, reporting a failure as a warning.
A directory that cannot be watched must not keep the others from
being synced."
  (condition-case err
      (vulpea-db-sync--watch-directory dir 'root)
    (error
     (display-warning 'vulpea
                      (format "Cannot watch %s: %s"
                              dir (error-message-string err))
                      :warning))))

(defun vulpea-db-sync--watch-file (path)
  "Watch file at PATH for change."
  (unless (assoc path vulpea-db-sync--watchers)
    (when (file-exists-p path)
      (let ((descriptor (file-notify-add-watch
                         path
                         '(change)
                         #'vulpea-db-sync--file-notify-callback)))
        (push (cons path descriptor) vulpea-db-sync--watchers)))))

(defun vulpea-db-sync--unwatch-file (path)
  "Stop watching file at PATH."
  (when-let* ((entry (assoc path vulpea-db-sync--watchers)))
    ;; PATH is typically already deleted, so its descriptor may be
    ;; dead; the entry must be pruned either way.
    (ignore-errors (file-notify-rm-watch (cdr entry)))
    (setq vulpea-db-sync--watchers
          (delq entry vulpea-db-sync--watchers))))

(defun vulpea-db-sync--unwatch-directory (dir)
  "Stop watching DIR and every watched directory beneath it.

Meant for a directory that was deleted or whose volume was
unmounted: the descriptors may already be dead, so each removal is
wrapped in `ignore-errors' and the entries are pruned regardless.
A path with no matching watch is a no-op."
  (let* ((dir (directory-file-name (expand-file-name dir)))
         (prefix (file-name-as-directory dir))
         kept)
    (dolist (entry vulpea-db-sync--watchers)
      (let ((path (directory-file-name (expand-file-name (car entry)))))
        (if (or (string= path dir)
                (string-prefix-p prefix path))
            (ignore-errors (file-notify-rm-watch (cdr entry)))
          (push entry kept))))
    (setq vulpea-db-sync--watchers (nreverse kept))))

(defun vulpea-db-sync--org-file-p (path)
  "Return non-nil when PATH points to a tracked org file.

Excludes:
- Files not matching tracked extensions
- Files in hidden directories (paths containing /.)"
  (and path
       (cl-loop for ext in (vulpea-db--all-extensions)
                thereis (string-suffix-p ext path))
       (not (string-search "/." path))))

(defun vulpea-db-sync--list-org-files (dir)
  "List all tracked org files in DIR recursively.

Uses `vulpea-db-sync--org-file-p' to filter files, ensuring
consistency with file watcher filtering.

DIR is expanded via `expand-file-name' to ensure returned paths
are absolute (e.g., ~/notes becomes /home/user/notes).  This
keeps paths consistent with `vulpea-db-sync--scan-files-async'
and prevents tilde-vs-absolute mismatches in database queries."
  (let ((dir (expand-file-name dir))
        (regex (mapconcat (lambda (ext)
                            (concat (regexp-quote ext) "\\'"))
                          (vulpea-db--all-extensions)
                          "\\|")))
    (mapcar #'vulpea-db-normalize-path
            (seq-filter #'vulpea-db-sync--org-file-p
                        ;; One unreadable subdirectory (lost+found on
                        ;; an external disk) is skipped, not an error
                        (directory-files-recursively dir regex nil t)))))

(defun vulpea-db-sync--parse-scan-output (output)
  "Return the tracked org files listed in OUTPUT, one path per line.

Subprocess output bypasses filename decoding, so paths arrive in
whatever normalization the file system uses (NFD on macOS); each is
canonicalized with `vulpea-db-normalize-path' to match paths obtained
through filename syscalls."
  (let ((start 0)
        (end (length output))
        files)
    ;; A literal search per line: `split-string' goes through the
    ;; regexp engine, several times slower on a long listing
    (while (< start end)
      (let* ((eol (or (string-search "\n" output start) end))
             (path (substring output start eol)))
        (when (vulpea-db-sync--org-file-p path)
          (push (vulpea-db-normalize-path path) files))
        (setq start (1+ eol))))
    (nreverse files)))

(defun vulpea-db-sync--fd-executable ()
  "Return the absolute path of fd, or nil when it is not installed.

Debian and Ubuntu install fd as fdfind, since fd there names another
program (the fdclone file manager).  That name is tried first: it only
ever means fd, while plain fd may be the file manager."
  (or (executable-find "fdfind")
      (executable-find "fd")))

(defun vulpea-db-sync--scan-command (dir)
  "Return the command that lists org files under DIR, an absolute path.
Uses fd, or find when fd is not installed."
  (let ((extensions (vulpea-db--all-extensions))
        (fd (vulpea-db-sync--fd-executable)))
    (if fd
        (append (list fd "--type" "f")
                (mapcan (lambda (ext)
                          (list "--extension" (substring ext 1)))
                        extensions)
                (list "--hidden" "--no-ignore"
                      "--exclude" ".*"
                      "." dir))
      (let* ((name-args
              (mapcar (lambda (ext)
                        (list "-name" (concat "*" ext)))
                      extensions))
             (name-clause
              (cl-loop for args in name-args
                       for first = t then nil
                       append (if first args (cons "-o" args)))))
        ;; The trailing slash makes find descend into a configured
        ;; directory that is itself a symlink (find without -H/-L
        ;; examines the link and stops; fd follows the search root on
        ;; its own)
        (append (list "find" (file-name-as-directory dir)
                      "-type" "f")
                (if (> (length name-args) 1)
                    (append '("(") name-clause '(")"))
                  name-clause)
                (list "-not" "-path" "*/.*"))))))

(defun vulpea-db-sync--cancel-scan ()
  "Stop the listing subprocess, if any, without calling its callback."
  (when-let* ((proc (get-process "vulpea-scan")))
    ;; The sentinel would take the kill for a failed listing and go on
    ;; to the next directory
    (set-process-sentinel proc #'ignore)
    (delete-process proc)
    ;; It may have been a poll, whose callback resets this
    (setq vulpea-db-sync--poll-scan-in-progress nil)))

(defun vulpea-db-sync--scan-files-async (dirs callback)
  "List org files in DIRS asynchronously, call CALLBACK with file list.

Uses fd (or find as fallback) subprocess to avoid blocking Emacs.
CALLBACK receives a list of absolute file paths.

An unreachable directory is skipped, and one that could not be read
in full contributes the files that were found.  Both end up in
`vulpea-db-sync--incomplete-roots', so CALLBACK can tell a deleted
file from one that was not listed."
  (setq vulpea-db-sync--incomplete-roots nil)
  (let (roots)
    (dolist (dir (mapcar #'expand-file-name dirs))
      ;; Looking at a remote directory may open a connection, on every
      ;; poll; the subprocess fails on it soon enough
      (if (or (file-remote-p dir) (vulpea-db-sync--reachable-p dir))
          (push dir roots)
        (push dir vulpea-db-sync--incomplete-roots)))
    (if roots
        (vulpea-db-sync--scan-roots-async (nreverse roots) nil callback)
      (run-at-time 0 nil callback nil))))

(defun vulpea-db-sync--scan-roots-async (roots listed callback)
  "List org files in ROOTS one after another, then call CALLBACK.

ROOTS are absolute paths.  LISTED holds the file lists of the
directories already done, last one first."
  (let ((root (car roots))
        (chunks nil)
        ;; A subprocess cannot start in a directory that is gone, and
        ;; the current buffer may well visit a file on the lost volume
        (default-directory "/"))
    (make-process
     :name "vulpea-scan"
     :command (vulpea-db-sync--scan-command root)
     :connection-type 'pipe
     :noquery t
     ;; Chunks are joined once at the end: appending each chunk to
     ;; the output read so far copies it again on every read
     :filter (lambda (_proc output)
               (push output chunks))
     :sentinel
     (lambda (proc event)
       (unless (process-live-p proc)
         (let ((output (apply #'concat (nreverse chunks))))
           (unless (string-prefix-p "finished" event)
             (vulpea-db-sync--scan-failed root event output))
           (push (vulpea-db-sync--parse-scan-output output) listed)
           (if (cdr roots)
               (vulpea-db-sync--scan-roots-async (cdr roots) listed callback)
             (funcall callback (apply #'append (nreverse listed))))))))))

(defun vulpea-db-sync--scan-failed (root event output)
  "Note that listing ROOT ended with EVENT after printing OUTPUT.

Also happens when a single subdirectory cannot be read.  Reported once
per directory, since polling lists it again every few seconds."
  (push root vulpea-db-sync--incomplete-roots)
  (unless (member root vulpea-db-sync--complained-roots)
    (push root vulpea-db-sync--complained-roots)
    ;; Errors share the pipe with the listing
    (let ((complaint (seq-find (lambda (line)
                                 (not (file-name-absolute-p line)))
                               (split-string output "\n" t))))
      (message "Vulpea: could not list all files in %s (%s)"
               root
               (concat (string-trim event)
                       (when complaint
                         (concat ": " (string-trim complaint))))))))

(defun vulpea-db-sync--drop-from-queue (path)
  "Remove PATH from the pending queue."
  (let (result)
    (dolist (entry vulpea-db-sync--queue)
      (unless (equal (car entry) path)
        (push entry result)))
    (setq vulpea-db-sync--queue (nreverse result))
    (setq vulpea-db-sync--queue-tail (last vulpea-db-sync--queue))
    (remhash path vulpea-db-sync--queue-set)
    (remhash path vulpea-db-sync--force-set)
    (vulpea-db-sync--end-run-if-drained)))

(defun vulpea-db-sync--purge-queue-under (dir)
  "Drop pending queue entries under DIR that are no longer tracked.

DIR must be in the normalized form of
`vulpea-db-sync--normalize-directory'.  An entry still covered by a
remaining member of `vulpea-db-sync-directories' is kept.  The
dedup set, the force marks and the tail pointer stay consistent."
  (let (kept)
    (dolist (entry vulpea-db-sync--queue)
      (if (and (vulpea-db-sync--under-directory-p (car entry) dir)
               (not (vulpea-db-sync-tracked-file-p (car entry))))
          (progn
            (remhash (car entry) vulpea-db-sync--queue-set)
            (remhash (car entry) vulpea-db-sync--force-set))
        (push entry kept)))
    (setq vulpea-db-sync--queue (nreverse kept))
    (setq vulpea-db-sync--queue-tail (last vulpea-db-sync--queue))
    (vulpea-db-sync--end-run-if-drained)))

(defun vulpea-db-sync--handle-removed-file (path)
  "Permanently remove PATH from database tracking.

PATH can be a file or directory. If PATH is a directory (detected
by trailing slash or by having files under it in the database),
all files under that directory are removed."
  (setq path (vulpea-db-sync--configured-path
              (vulpea-db-normalize-path path)))
  (vulpea-db-sync--drop-from-queue path)
  (vulpea-db-sync--unwatch-file path)
  (let ((db (vulpea-db))
        (removed nil)
        (vulpea-db--pending-removal-announcements nil))
    (vulpea-db--with-transaction db
      ;; Try exact match first
      (vulpea-db--forget-file path)
      ;; Also handle directory removal - delete all files under this path
      ;; This handles the case when a directory is deleted externally
      ;; Use GLOB instead of LIKE - GLOB uses * and ? as wildcards,
      ;; which avoids issues with % and _ in directory names
      (let* ((dir-prefix (if (string-suffix-p "/" path)
                             path
                           (concat path "/")))
             ;; Escape GLOB special characters: *, ?, [
             (escaped-prefix (vulpea-db--escape-glob-pattern dir-prefix))
             (glob-pattern (concat escaped-prefix "*")))
        (dolist (file-path (mapcar #'car
                                   (emacsql db [:select path :from files
                                                :where (glob path $s1)]
                                            glob-pattern)))
          ;; Read the ids before the rows holding them go: `org-id'
          ;; keeps its own index of them, and nothing else prunes it.
          (let ((ids (vulpea-db--get-file-note-ids file-path)))
            (vulpea-db--delete-file-notes file-path)
            (vulpea-db--unregister-id-locations ids file-path))
          ;; One announcement per tracked file under the directory,
          ;; never one for the directory itself.
          (vulpea-db--announce-removal file-path)
          (push file-path removed))
        (emacsql db [:delete :from files :where (glob path $s1)]
                 glob-pattern)
        ;; Dir-locals rows under a removed directory are gone too; no
        ;; reaction needed, there is nothing left under them to re-index
        (emacsql db [:delete :from dir-locals-files :where (glob path $s1)]
                 glob-pattern)))
    (vulpea-db--flush-removal-announcements)
    (when (and removed
               (seq-some (lambda (dir)
                           (vulpea-db-sync--same-directory-p dir path))
                         vulpea-db-sync-directories))
      (vulpea-db-sync--announce-emptied-roots removed removed))))

(defun vulpea-db-sync--file-notify-callback (event)
  "Handle file notification EVENT."
  (pcase-let ((`(,descriptor ,action ,file . ,rest) event))
    (pcase action
      ((or 'changed 'created 'attribute-changed)
       (cond
        ((and file (file-directory-p file) (eq action 'created))
         (vulpea-db-sync--watch-directory file))
        ((vulpea-db-sync--dir-locals-file-p file)
         (vulpea-db-sync--handle-dir-locals-event file))
        ((vulpea-db-sync--org-file-p file)
         (vulpea-db-sync--enqueue-change file))))
      ('deleted
       (cond
        ((vulpea-db-sync--dir-locals-file-p file)
         (vulpea-db-sync--handle-dir-locals-event file))
        ((vulpea-db-sync--org-file-p file)
         (vulpea-db-sync--handle-removed-file file))
        ;; Anything else may be a watched directory.  It is gone from
        ;; disk, so membership in the watcher table is the only way to
        ;; tell; its own watch and any child watches are dead now.
        (file
         (vulpea-db-sync--unwatch-directory file))))
      ('stopped
       ;; The watch is dead: its directory was deleted or its volume
       ;; unmounted.  Drop the entry so the dead descriptor is not
       ;; kept around and removed again on `vulpea-db-sync--stop'.
       ;; The path must agree too: on Emacs 31 this event is
       ;; delivered asynchronously, and by then the backend may have
       ;; reused the descriptor for a newer watch that must survive.
       (when-let* ((entry (rassoc descriptor vulpea-db-sync--watchers)))
         (when (or (null file)
                   (equal (directory-file-name (expand-file-name (car entry)))
                          (directory-file-name (expand-file-name file))))
           (setq vulpea-db-sync--watchers
                 (delq entry vulpea-db-sync--watchers)))))
      ('renamed
       (pcase rest
         (`(,new-path)
          (cond
           ((vulpea-db-sync--dir-locals-file-p file)
            (vulpea-db-sync--handle-dir-locals-event file))
           ((vulpea-db-sync--org-file-p file)
            (vulpea-db-sync--handle-removed-file file)))
          (cond
           ((vulpea-db-sync--dir-locals-file-p new-path)
            (vulpea-db-sync--handle-dir-locals-event new-path))
           ((vulpea-db-sync--org-file-p new-path)
            (vulpea-db-sync--enqueue new-path)))))))
    nil))

(defvar vulpea-db-sync--spelled-directories-cache nil
  "Expanded `vulpea-db-sync-directories', as (DIRS DEFAULT-DIR . EXPANDED).
DIRS is a copy of the list EXPANDED was made from and DEFAULT-DIR the
`default-directory' it was made in.")

(defun vulpea-db-sync--spelled-directories ()
  "Return `vulpea-db-sync-directories' expanded, as directory names.
Every enqueued path is checked against them; expanding each entry
again for every file is wasted work when the list did not change."
  (let ((cache vulpea-db-sync--spelled-directories-cache))
    (if (and cache
             (equal (car cache) vulpea-db-sync-directories)
             (equal (cadr cache) default-directory))
        (cddr cache)
      (let ((expanded (mapcar (lambda (dir)
                                (file-name-as-directory (expand-file-name dir)))
                              vulpea-db-sync-directories)))
        (setq vulpea-db-sync--spelled-directories-cache
              (cons (copy-sequence vulpea-db-sync-directories)
                    (cons default-directory expanded)))
        expanded))))

(defun vulpea-db-sync--configured-path (path)
  "Return PATH re-spelled under the configured directory name.

When a `vulpea-db-sync-directories' entry is a symlink, both
filenotify (which watches the entry's truename, see
`vulpea-db-sync--watch-directory') and fswatch on macOS report
events spelled under the truename, while scans and the database key
files by the configured name.  Keyed as-is, such a path would give
the same file a second row, and its note updates would then be
silently dropped by the INSERT OR IGNORE id conflict with the row
under the configured spelling.

PATH is translated by replacing a configured entry's truename
prefix with the entry itself.  A PATH already under a configured
directory as spelled (the common case, checked first with plain
string comparison) is returned unchanged, as is a PATH under no
configured directory at all."
  (if (or (null path)
          (null vulpea-db-sync-directories)
          (let ((tail (vulpea-db-sync--spelled-directories)))
            (while (and tail (not (string-prefix-p (car tail) path)))
              (setq tail (cdr tail)))
            tail))
      path
    (or (seq-some
         (lambda (dir)
           (let* ((spelled (file-name-as-directory (expand-file-name dir)))
                  (true (file-name-as-directory (file-truename dir))))
             (and (not (equal spelled true))
                  (cond
                   ((string-prefix-p true path)
                    (concat spelled (substring path (length true))))
                   ;; PATH is the entry itself, spelled as truename
                   ;; without a trailing slash (a directory event)
                   ((equal (directory-file-name true) path)
                    (directory-file-name spelled))))))
         vulpea-db-sync-directories)
        path)))

(defun vulpea-db-sync--enqueue (path &optional force no-count)
  "Add PATH to update queue.

With FORCE non-nil, PATH is re-indexed even if its content is
unchanged (see `vulpea-db-sync--force-set').  A force mark also
upgrades an already-queued entry.

With NO-COUNT non-nil the entry does not increment the progress
total: used when re-queueing an entry that was already counted
\(flow-control saturation retries), which would otherwise inflate
the reported total on every retry."
  (setq path (vulpea-db-sync--configured-path
              (vulpea-db-normalize-path path)))
  (let ((timestamp (float-time)))
    (when force
      (puthash path t vulpea-db-sync--force-set))
    (unless (gethash path vulpea-db-sync--queue-set)
      (puthash path t vulpea-db-sync--queue-set)

      ;; Add new entry at the tail to maintain FIFO order
      (let ((node (list (cons path timestamp))))
        (if vulpea-db-sync--queue
            (setcdr vulpea-db-sync--queue-tail node)
          (setq vulpea-db-sync--queue node))
        (setq vulpea-db-sync--queue-tail node))

      ;; Push the batch back until enqueueing goes quiet.  A scan
      ;; enqueues thousands of files in a row, so instead of re-arming
      ;; the timer for each, the timer checks when it fires (see
      ;; `vulpea-db-sync--batch-timer').
      (setq vulpea-db-sync--last-enqueue timestamp)
      (unless (and vulpea-db-sync--timer
                   (memq vulpea-db-sync--timer timer-list))
        (setq vulpea-db-sync--timer
              (run-with-timer vulpea-db-sync-batch-delay nil
                              #'vulpea-db-sync--batch-timer)))

      ;; When a sync is already in progress, account for newly discovered files
      (when (and (not no-count)
                 (> vulpea-db-sync--queue-total 0))
        (setq vulpea-db-sync--queue-total
              (1+ vulpea-db-sync--queue-total))))))

(defun vulpea-db-sync--file-stamp (attrs)
  "Return the (MTIME . SIZE) stamp of file attributes ATTRS."
  (cons (float-time (file-attribute-modification-time attrs))
        (file-attribute-size attrs)))

(defun vulpea-db-sync--after-save ()
  "Queue the note the current buffer was just saved to.

Runs on `after-save-hook' while autosync is enabled.  The watchers
would report the save too, but fswatch only does so after its
latency (see `vulpea-db-sync--fswatch-latency-args'), and polling
after its interval;
queueing here lets the index catch up with the save right away.
The save's stamp is recorded so the watcher event for it can be told
apart from a later change (see `vulpea-db-sync--saved-stamps').

Only notes under `vulpea-db-sync-directories' as spelled (or under a
root's truename, which is re-spelled) are queued here; a file reached
through some other symlink is left to the watchers, which resolve it
the usual way."
  (when-let* ((file buffer-file-name)
              ((vulpea-db-sync--org-file-p file))
              (path (vulpea-db-sync--configured-path
                     (vulpea-db-normalize-path file)))
              ((seq-some (lambda (dir)
                           (vulpea-db-sync--under-directory-p path dir))
                         (vulpea-db-sync--spelled-directories)))
              (attrs (file-attributes path)))
    (puthash path (vulpea-db-sync--file-stamp attrs)
             vulpea-db-sync--saved-stamps)
    (vulpea-db-sync--enqueue path)))

(defun vulpea-db-sync--enqueue-change (path &optional attrs)
  "Queue PATH, reported changed by a watcher, unless a save queued it.

A save in this Emacs queued the file already when its stamp still
matches the one `vulpea-db-sync--after-save' recorded; the event is
the watcher catching up.  Otherwise the record is stale and dropped.
ATTRS are PATH's `file-attributes' when the caller already has them."
  (setq path (vulpea-db-sync--configured-path
              (vulpea-db-normalize-path path)))
  (let ((saved (gethash path vulpea-db-sync--saved-stamps)))
    (unless (and saved
                 (when-let* ((attrs (or attrs (file-attributes path))))
                   (equal saved (vulpea-db-sync--file-stamp attrs))))
      (when saved
        (remhash path vulpea-db-sync--saved-stamps))
      (vulpea-db-sync--enqueue path))))

(defmacro vulpea-db-sync--flushing-deferred-claimants (&rest body)
  "Execute BODY, then re-index claimants it could not resolve in place.

Claim resolution inside a synchronous scan transaction cannot
re-index a claimant there and then, so it defers the path instead
\(see `vulpea-db--deferred-claimants').  Flushing right after the
transaction keeps the heal within the same scan - the prefetched
hash cache would otherwise skip a claimant whose change-detection
row was dropped mid-scan.

Removal announcements queued inside BODY's transaction (a queued
file found deleted mid-scan is forgotten there, see
`vulpea-db--pending-removal-announcements') are flushed the same
way, before the claimants: a claimant's re-index announces itself,
and those announcements should follow the removals that caused
them."
  (declare (indent 0))
  `(let ((vulpea-db--deferred-claimants nil)
         (vulpea-db--pending-removal-announcements nil))
     ,@body
     (vulpea-db--flush-removal-announcements)
     (dolist (claimant vulpea-db--deferred-claimants)
       (when (file-exists-p claimant)
         (vulpea-db-update-file claimant)))))

(defun vulpea-db-sync--batch-timer ()
  "Process the queue once `vulpea-db-sync-batch-delay' passed quietly.
Armed by `vulpea-db-sync--enqueue'; while files keep arriving, waits
for the rest of the delay after the last one."
  (let ((wait (- (+ vulpea-db-sync--last-enqueue vulpea-db-sync-batch-delay)
                 (float-time))))
    (if (> wait 0)
        (setq vulpea-db-sync--timer
              (run-with-timer wait nil #'vulpea-db-sync--batch-timer))
      (vulpea-db-sync--process-queue))))

(defun vulpea-db-sync--worker-low-water ()
  "Return how many worker slots must be free before the next batch.
Half the window, so a busy worker gets batches of a useful size
instead of a file or two each time a reply frees a slot, while the
other half keeps it busy."
  (min vulpea-db-sync-batch-size
       (max 1 (/ vulpea-db-worker-max-in-flight 2))))

(defun vulpea-db-sync--format-counts (updated unchanged failed)
  "Format UPDATED, UNCHANGED and FAILED file counts for a status line.
FAILED is left out when it is zero."
  (concat (format "%d updated, %d unchanged" updated unchanged)
          (if (> failed 0) (format ", %d failed" failed) "")))

(defun vulpea-db-sync--warn-not-indexed ()
  "Warn about the files in `vulpea-db-sync--not-indexed' and forget them.
Files deleted since they failed do not count.  Does nothing when there
are none, or while the warning is held."
  (unless vulpea-db-sync--hold-warning
    (let ((count (seq-count #'file-exists-p
                            (hash-table-keys vulpea-db-sync--not-indexed))))
      (clrhash vulpea-db-sync--not-indexed)
      (when (> count 0)
        (display-warning
         'vulpea
         (format (concat "%d file%s could not be indexed, so the database is "
                         "missing their notes or has old versions of them.  "
                         "See the *Messages* buffer for the errors.")
                 count (if (= count 1) "" "s"))
         :warning)))))

(defun vulpea-db-sync--end-announced ()
  "End the current sync once the queue and the worker are done with it.
Files that failed get one warning for the whole sync.  A sync that was
not announced ends silently; the error itself was shown already."
  (let ((announced vulpea-db-sync--announced))
    (setq vulpea-db-sync--announced nil)
    (cond
     (announced (vulpea-db-sync--warn-not-indexed))
     ((not vulpea-db-sync--hold-warning)
      (clrhash vulpea-db-sync--not-indexed)))))

(defun vulpea-db-sync--end-run ()
  "Reset the bookkeeping of a queue run that has ended.
The next batch then starts a new run, with its own announcement.  The
announce flag stays while background work is still in flight; the
worker done handler clears it with its completion summary."
  (setq vulpea-db-sync--queue-total 0
        vulpea-db-sync--processed-total 0
        vulpea-db-sync--updated-total 0
        vulpea-db-sync--failed-total 0
        vulpea-db-sync--sync-start-time nil)
  (clrhash vulpea-db-sync--queue-set)
  (when (zerop vulpea-db-sync--async-dispatched)
    (vulpea-db-sync--end-announced)))

(defun vulpea-db-sync--end-run-if-drained ()
  "End the queue run when dropping entries left the queue empty.
Such a run never reaches the end of `vulpea-db-sync--process-queue',
where it would otherwise end."
  (unless (or vulpea-db-sync--queue vulpea-db-sync--processing)
    (vulpea-db-sync--end-run)))

(defun vulpea-db-sync--process-queue ()
  "Process queued file update."
  ;; Until the worker request window has room for a batch, leave the
  ;; queue alone and retry shortly - pulling a batch only to put it
  ;; back would churn the main thread for nothing during bulk syncs
  (if (and vulpea-db-sync--queue
           (not vulpea-db-sync--processing)
           vulpea-db-async-extraction
           (< (vulpea-db-worker-free-slots)
              (vulpea-db-sync--worker-low-water)))
      (progn
        (when vulpea-db-sync--timer
          (cancel-timer vulpea-db-sync--timer))
        (setq vulpea-db-sync--timer
              (run-with-timer 0.05 nil #'vulpea-db-sync--process-queue)))
  (when (and vulpea-db-sync--queue
             (not vulpea-db-sync--processing))
    (setq vulpea-db-sync--processing t)
    (unwind-protect
        (let* ((vulpea-db-sync--batch-start-time (current-time))
               ;; Never more than the worker window has room for:
               ;; every file in the batch may need a slot, and one
               ;; that finds none would have to go back to the queue
               (batch (seq-take vulpea-db-sync--queue
                                (if vulpea-db-async-extraction
                                    (min vulpea-db-sync-batch-size
                                         (vulpea-db-worker-free-slots))
                                  vulpea-db-sync-batch-size)))
               (batch-size (length batch))
               (paths (mapcar #'car batch))
               (db (vulpea-db))
               (updated 0)
               (unchanged 0)
               (failed 0)
               (unchanged-paths nil)
               (dispatched 0))

          ;; Initialize totals if starting fresh
          (when (zerop vulpea-db-sync--processed-total)
            (setq vulpea-db-sync--queue-total (length vulpea-db-sync--queue)
                  vulpea-db-sync--updated-total 0
                  vulpea-db-sync--failed-total 0
                  vulpea-db-sync--sync-start-time (current-time))
            (when (and (> vulpea-db-sync--queue-total 1)
                       (not vulpea-db-sync--announced))
              (setq vulpea-db-sync--announced t)
              (vulpea-db-sync--message "Vulpea: Syncing %d file%s..."
                                       vulpea-db-sync--queue-total
                                       (if (= vulpea-db-sync--queue-total 1) "" "s"))))

          ;; Remove processed items from queue
          (setq vulpea-db-sync--queue
                (seq-drop vulpea-db-sync--queue batch-size))
          (unless vulpea-db-sync--queue
            (setq vulpea-db-sync--queue-tail nil))
          (dolist (path paths)
            (remhash path vulpea-db-sync--queue-set))

          ;; Fetch all file hashes in one query (huge speedup)
          (let ((hash-cache (vulpea-db--get-file-hashes paths)))

            ;; Split off files the extraction worker will handle:
            ;; for those, only a cheap mtime/size comparison happens
            ;; here - reading, hashing, parsing and extraction all
            ;; run in the worker subprocess.  Forced entries (parser
            ;; or settings changed) skip change detection entirely.
            ;; A mirrored setting changed in place since the last
            ;; batch fired no watcher; bring the worker up to date.
            (when vulpea-db-async-extraction
              (vulpea-db-worker-refresh-if-changed))
            (let (sync-paths)
              ;; One group: in full-write mode the worker then writes
              ;; the batch together instead of a transaction per file.
              ;; It ends before this process writes anything itself,
              ;; so the worker never holds results this process waits
              ;; on.
              (vulpea-db-worker-with-grouped-requests
                (dolist (path paths)
                  (let ((force (gethash path vulpea-db-sync--force-set)))
                    (remhash path vulpea-db-sync--force-set)
                    (cond
                     ;; The batch fits the worker window (see above), so
                     ;; every file sent here finds a slot
                     ((and vulpea-db-async-extraction
                           (vulpea-db-worker-should-handle-p path))
                      (condition-case err
                          (when-let* ((attrs (file-attributes path)))
                            (if (or force
                                    (vulpea-db-sync--changed-on-disk-p
                                     path hash-cache attrs))
                                (progn
                                  (when (zerop vulpea-db-sync--async-dispatched)
                                    (setq vulpea-db-sync--async-applied 0
                                          vulpea-db-sync--async-unchanged 0
                                          vulpea-db-sync--async-failed 0
                                          vulpea-db-sync--async-start-time
                                          (current-time)))
                                  (vulpea-db-worker-request path force)
                                  (setq vulpea-db-sync--async-dispatched
                                        (1+ vulpea-db-sync--async-dispatched))
                                  (setq dispatched (1+ dispatched)))
                              (setq unchanged (1+ unchanged))
                              (push path unchanged-paths)))
                        (error
                         ;; Worker spawn/send failure: fall back to
                         ;; synchronous processing in this batch so an
                         ;; environmental failure cannot silently drop
                         ;; the file
                         (message "Vulpea: Error dispatching %s (falling back to sync): %s"
                                  path (error-message-string err))
                         (push (cons path force) sync-paths))))
                     (t
                      (push (cons path force) sync-paths))))))

              ;; Process the rest in a single transaction as before.
              ;; If it cannot get the write lock within the busy timeout
              ;; (another Emacs, or the full-write worker committing a
              ;; large file), nothing was written: put the files back.
              (when sync-paths
                (let ((updated-before updated)
                      (unchanged-before unchanged)
                      (failed-before failed)
                      (unchanged-paths-before unchanged-paths))
                  (condition-case err
                      (vulpea-db-sync--flushing-deferred-claimants
                        (vulpea-db--with-transaction db
                          (pcase-dolist (`(,path . ,force) (reverse sync-paths))
                            (condition-case err
                                (when (file-exists-p path)
                                  (cond
                                   (force
                                    (vulpea-db-update-file path)
                                    (setq updated (1+ updated)))
                                   ((vulpea-db-sync--update-file-if-changed path hash-cache)
                                    (setq updated (1+ updated)))
                                   (t
                                    (setq unchanged (1+ unchanged))
                                    (push path unchanged-paths)))
                                  (remhash path vulpea-db-sync--not-indexed))
                              (error
                               (setq failed (1+ failed))
                               (puthash path t vulpea-db-sync--not-indexed)
                               (message "Vulpea: Error updating %s: %s"
                                        path (error-message-string err)))))))
                    ((sqlite-locked-error emacsql-locked)
                     (setq updated updated-before
                           unchanged unchanged-before
                           failed failed-before
                           unchanged-paths unchanged-paths-before)
                     (vulpea-db-sync--message
                      "Vulpea: database busy (%s), will retry %d files"
                      (error-message-string err) (length sync-paths))
                     (pcase-dolist (`(,path . ,force) sync-paths)
                       (vulpea-db-sync--enqueue path force 'no-count)))))))

            ;; Skipped files were not read, so nothing registered
            ;; their ids with org-id; put back what it is missing.
            (vulpea-db-sync--register-org-ids-for unchanged-paths))

          ;; Update totals
          (setq vulpea-db-sync--processed-total (+ vulpea-db-sync--processed-total
                                                   updated unchanged failed)
                vulpea-db-sync--updated-total (+ vulpea-db-sync--updated-total updated)
                vulpea-db-sync--failed-total (+ vulpea-db-sync--failed-total failed))

          (when vulpea-db-sync-debug
            (message "[vulpea-sync] batch: %.0fms (%d files, %d updated, %d unchanged, %d failed, %d dispatched)"
                     (* 1000 (float-time (time-subtract (current-time) vulpea-db-sync--batch-start-time)))
                     batch-size updated unchanged failed dispatched))

          ;; Report progress (synchronous processing only; background
          ;; extraction reports through the worker done hook)
          (when (and vulpea-db-sync-progress-interval
                     (> vulpea-db-sync--processed-total 0)
                     (> vulpea-db-sync--queue-total vulpea-db-sync-progress-interval)
                     (or (zerop (mod vulpea-db-sync--processed-total
                                     vulpea-db-sync-progress-interval))
                         (null vulpea-db-sync--queue)))
            (vulpea-db-sync--message "Vulpea: Progress: %d/%d files (%s)"
                                     vulpea-db-sync--processed-total
                                     vulpea-db-sync--queue-total
                                     (vulpea-db-sync--format-counts
                                      vulpea-db-sync--updated-total
                                      (- vulpea-db-sync--processed-total
                                         vulpea-db-sync--updated-total
                                         vulpea-db-sync--failed-total)
                                      vulpea-db-sync--failed-total)))

          ;; Final summary when done.  Only an announced sync reports
          ;; completion: a single saved file syncs silently, so the
          ;; summary does not replace what the saving command showed.
          (when (null vulpea-db-sync--queue)
            (when (and vulpea-db-sync--announced
                       (> vulpea-db-sync--processed-total 0))
              (let ((duration (when vulpea-db-sync--sync-start-time
                                (float-time (time-subtract (current-time)
                                                           vulpea-db-sync--sync-start-time)))))
                (vulpea-db-sync--message "Vulpea: Sync complete - %d file%s (%s%s)"
                                         vulpea-db-sync--processed-total
                                         (if (= vulpea-db-sync--processed-total 1) "" "s")
                                         (vulpea-db-sync--format-counts
                                          vulpea-db-sync--updated-total
                                          (- vulpea-db-sync--processed-total
                                             vulpea-db-sync--updated-total
                                             vulpea-db-sync--failed-total)
                                          vulpea-db-sync--failed-total)
                                         (if duration
                                             (format ", %.2fs" duration)
                                           ""))))
            (vulpea-db-sync--end-run)))

      (setq vulpea-db-sync--processing nil)

      ;; If queue still has items, schedule another processing
      (when vulpea-db-sync--queue
        (when vulpea-db-sync--timer
          (cancel-timer vulpea-db-sync--timer))
        (setq vulpea-db-sync--timer
              (run-with-timer vulpea-db-sync-batch-delay nil
                              #'vulpea-db-sync--process-queue)))))))

(defun vulpea-db-sync--worker-done (path status count)
  "Track background extraction completions for progress reporting.

Registered on `vulpea-db-worker-done-functions' while autosync is
enabled.  STATUS `stale' and `requeued' are terminal for the current
dispatch - their retry re-enters the queue and counts anew.  An
`error' for a PATH that is gone is a deleted file, not a failure.
COUNT is unused beyond distinguishing applied results.

Emits the honest completion message: background sync complete only
fires when the last in-flight file has actually landed in the
database, not when it was dispatched, and only for a sync that was
announced (see `vulpea-db-sync--announced')."
  (ignore count)
  (when (> vulpea-db-sync--async-dispatched 0)
    (pcase status
      ('applied (setq vulpea-db-sync--async-applied
                      (1+ vulpea-db-sync--async-applied)))
      ('unchanged (setq vulpea-db-sync--async-unchanged
                        (1+ vulpea-db-sync--async-unchanged)))
      ('error (when (file-exists-p path)
                (setq vulpea-db-sync--async-failed
                      (1+ vulpea-db-sync--async-failed))
                (puthash path t vulpea-db-sync--not-indexed)))
      (_ nil))
    (when (memq status '(applied unchanged))
      (remhash path vulpea-db-sync--not-indexed))
    (setq vulpea-db-sync--async-dispatched
          (1- vulpea-db-sync--async-dispatched))
    (setq vulpea-db-sync--async-completed
          (1+ vulpea-db-sync--async-completed))
    ;; Periodic progress: one line per interval, with the full picture
    (when (and vulpea-db-sync-progress-interval
               (> vulpea-db-sync--async-dispatched 0)
               (zerop (mod vulpea-db-sync--async-completed
                           vulpea-db-sync-progress-interval)))
      (vulpea-db-sync--message
       "Vulpea: background sync: %d done, %d in flight, %d queued"
       vulpea-db-sync--async-completed
       vulpea-db-sync--async-dispatched
       (hash-table-count vulpea-db-sync--queue-set)))
    (when (zerop vulpea-db-sync--async-dispatched)
      (let ((total (+ vulpea-db-sync--async-applied
                      vulpea-db-sync--async-unchanged
                      vulpea-db-sync--async-failed))
            (duration (when vulpea-db-sync--async-start-time
                        (float-time
                         (time-subtract (current-time)
                                        vulpea-db-sync--async-start-time)))))
        (when (and vulpea-db-sync--announced (> total 0))
          (vulpea-db-sync--message
           "Vulpea: background sync complete - %d file%s (%s%s)"
           total (if (= total 1) "" "s")
           (vulpea-db-sync--format-counts vulpea-db-sync--async-applied
                                          vulpea-db-sync--async-unchanged
                                          vulpea-db-sync--async-failed)
           (if duration (format ", %.2fs" duration) "")))
        (setq vulpea-db-sync--async-applied 0
              vulpea-db-sync--async-unchanged 0
              vulpea-db-sync--async-failed 0
              vulpea-db-sync--async-completed 0
              vulpea-db-sync--async-start-time nil)
        ;; A scan sends the worker only its changed files, so the
        ;; worker can be done while the queue still holds the rest of
        ;; the same sync.  Ending it here would silence what follows;
        ;; the queue clears the flag when it finishes instead.
        (when (and (null vulpea-db-sync--queue)
                   (not vulpea-db-sync--processing))
          (vulpea-db-sync--end-announced))))))

(defun vulpea-db-sync--changed-on-disk-p (path &optional hash-cache attrs)
  "Return non-nil when PATH's stamp differs from the stored one.

Compares mtime and size only - no content hashing, so this never
reads the file.  A file touched without a content change reports as
changed here; the extraction worker disambiguates by comparing
content hashes before rewriting anything.

HASH-CACHE is an optional hash table mapping paths to stored info,
as built by the queue processor; without it the database is queried
directly.  ATTRS are PATH's `file-attributes' when the caller already
has them."
  (let ((attrs (or attrs (file-attributes path))))
    (and attrs
         (let ((stored (if hash-cache
                           (gethash path hash-cache)
                         (vulpea-db--get-file-hash path))))
           (or (null stored)
               (not (equal (plist-get stored :mtime)
                           (float-time
                            (file-attribute-modification-time attrs))))
               (not (equal (plist-get stored :size)
                           (file-attribute-size attrs))))))))

(cl-defun vulpea-db-sync--update-file-if-changed (path &optional hash-cache)
  "Update database for PATH only if file has changed.

Uses content hash and mtime to detect changes.
HASH-CACHE is an optional hash table mapping paths to stored info.
If not provided, queries database directly (slower).
Returns t if file was updated, nil if unchanged, \\='deleted if file
no longer exists."
  (let ((attrs (file-attributes path)))
    (unless attrs
      ;; File was deleted between queue and processing, so forget it
      ;; rather than only dropping its notes: a file appearing at this
      ;; path later is a new file, not an unchanged one.
      (vulpea-db--forget-file path)
      (cl-return-from vulpea-db-sync--update-file-if-changed 'deleted))
    (let* ((current-mtime (float-time (file-attribute-modification-time attrs)))
           (current-size (file-attribute-size attrs))
           (stored-info (if hash-cache
                            (gethash path hash-cache)
                          (vulpea-db--get-file-hash path))))

    (if (or (null stored-info)
            (not (equal (plist-get stored-info :mtime) current-mtime))
            (not (equal (plist-get stored-info :size) current-size)))
        ;; File changed, compute hash to verify
        (let ((current-hash (with-temp-buffer
                              (insert-file-contents path)
                              (secure-hash 'sha256 (current-buffer)))))
          (if (or (null stored-info)
                  (not (equal (plist-get stored-info :hash) current-hash)))
              ;; Hash differs, update database
              (progn
                (vulpea-db-update-file path)
                t)
            ;; Hash same, no update needed
            nil))
      ;; No change detected
      nil))))

;;; Cleanup

(defun vulpea-db-sync--purge-denormalized-rows ()
  "Remove rows keyed by non-canonical paths.

Rows written before path normalization was in effect (or by a
process with different filename decoding) can be keyed by a
differently-normalized twin of the canonical path - on macOS an NFD
variant of an NFC path, or on Windows a path with backslash
separators, addressing the same file.  Such rows can
never be updated again, since every write goes through
`vulpea-db-normalize-path', yet `file-exists-p' reports their path
as existing on normalization-insensitive file systems, so regular
deleted-file cleanup keeps them forever.  Consumers that resolve a
note through such a row then read stale hashes and metadata.

Deletes notes and files rows keyed by a non-canonical path, plus the
canonical files row of the same file: the canonical notes rows may
never have been written (inserts are OR IGNORE, so an id conflict
with a legacy row silently dropped them), and removing the files row
forces a full re-index of the file on the next scan.

Returns number of purged paths."
  (if (not (or vulpea-db-path-normalization (eq system-type 'windows-nt)))
      0
    (let* ((db (vulpea-db))
           (note-paths (mapcar #'car (emacsql db [:select :distinct [path]
                                                  :from notes])))
           (file-paths (mapcar #'car (emacsql db [:select path :from files])))
           (purged 0))
      (vulpea-db--with-transaction db
        (dolist (path (delete-dups (append note-paths file-paths)))
          (let ((canonical (vulpea-db-normalize-path path)))
            (unless (equal path canonical)
              (emacsql db [:delete :from notes :where (= path $s1)] path)
              (emacsql db [:delete :from files :where (= path $s1)] path)
              (emacsql db [:delete :from files :where (= path $s1)] canonical)
              (setq purged (1+ purged))))))
      (when (> purged 0)
        (vulpea-db-sync--message
         "Vulpea: Purged %d database row(s) keyed by non-canonical path%s"
         purged (if (= purged 1) "" "s")))
      purged)))

(defun vulpea-db-sync--purge-orphan-notes (db)
  "Forget notes in DB whose path has no files row and no file on disk.

Notes and files rows are normally removed together, but a crash or
a rename race can leave notes pointing at a path the files table no
longer tracks.  Deleting by files-table paths never reaches such
rows, so they persist indefinitely: they resolve ids to dead paths
and shadow re-indexing of the moved file (its ids are taken).

A missing files row is also how a re-read is asked for - claim
resolution drops it and queues the file - so a path whose file is
still on disk is left to that queued re-index.  Forgetting goes
through `vulpea-db--forget-file', so freed ids reach their
claimants and removals are announced.

Returns the number of paths forgotten."
  (let ((paths (mapcar #'car
                       (emacsql db [:select :distinct [path] :from notes
                                    :where path :not-in [:select path
                                                         :from files]])))
        (purged 0))
    (dolist (path paths purged)
      (unless (file-exists-p path)
        (vulpea-db--forget-file path)
        (setq purged (1+ purged))))))

(defun vulpea-db-sync--cleanup-deleted-files ()
  "Remove database entries for files that no longer exist.

Returns count of removed files."
  (vulpea-db-sync--purge-denormalized-rows)
  (let* ((db (vulpea-db))
         (all-paths (mapcar #'car (emacsql db [:select path :from files])))
         (vulpea-db--pending-removal-announcements nil)
         (deleted nil))
    (vulpea-db-sync--flushing-deferred-claimants
      (vulpea-db--with-transaction db
        (dolist (path all-paths)
          (unless (file-exists-p path)
            (vulpea-db--forget-file path)
            (push path deleted)))
        (vulpea-db-sync--purge-orphan-notes db)))
    (vulpea-db--flush-removal-announcements)
    (vulpea-db-sync--report-deleted deleted all-paths)
    (length deleted)))

(defun vulpea-db-sync--cleanup-deleted-files-using (existing-files &optional dir)
  "Remove DB entries for files not in EXISTING-FILES list.

EXISTING-FILES is a list of absolute paths known to exist on disk
\(typically from an fd/find subprocess).  This avoids per-file
`file-exists-p' calls by comparing against the known set.

A tracked path missing from the set is rechecked on disk before it is
deleted: EXISTING-FILES is a snapshot, and a file indexed after it was
taken is live yet absent from it.  An untracked path is removed whether
or not it exists, since a file outside the synced directories is gone
as far as the database is concerned.

When DIR is non-nil, only rows under it are considered, without those
of a root nested in it that is unreachable.  DIR must be in the
normalized form of `vulpea-db-sync--normalize-directory'.

Returns count of removed files."
  (vulpea-db-sync--purge-denormalized-rows)
  (let* ((db (vulpea-db))
         (existing-set (make-hash-table :test 'equal :size (length existing-files)))
         (all-paths (mapcar #'car (emacsql db [:select path :from files])))
         (vulpea-db--pending-removal-announcements nil)
         (deleted nil))
    (when dir
      (setq all-paths (vulpea-db-sync--drop-unlisted
                       (seq-filter
                        (lambda (path)
                          (vulpea-db-sync--under-directory-p path dir))
                        all-paths))))
    ;; Build set of existing files for O(1) lookup.  Canonicalize:
    ;; the list typically comes from an fd/find subprocess, whose
    ;; output bypasses filename decoding.
    (dolist (f existing-files)
      (puthash (vulpea-db-normalize-path f) t existing-set))
    (vulpea-db-sync--flushing-deferred-claimants
      (vulpea-db--with-transaction db
        (dolist (path all-paths)
          (unless (or (gethash path existing-set)
                      (and (vulpea-db-sync-tracked-file-p path)
                           (file-exists-p path)))
            (vulpea-db--forget-file path)
            (push path deleted)))
        (vulpea-db-sync--purge-orphan-notes db)))
    (vulpea-db--flush-removal-announcements)
    (vulpea-db-sync--report-deleted deleted all-paths)
    (length deleted)))

(defun vulpea-db-sync-tracked-file-p (path)
  "Return non-nil when PATH lives under a synced directory.

PATH is checked against `vulpea-db-sync-directories'.  Both PATH and
each directory are resolved with `file-truename' before comparing, so a
directory reached through a symlink still matches when only one side of
the comparison carries the link (for example a Termux storage link, or
an iCloud or Dropbox path).  On Windows the comparison is
case-insensitive.  Returns nil when PATH is nil or not absolute, or when
no directories are configured.

PATH may name a file or a directory; only membership is checked, so the
file need not exist."
  (when (and path
             (file-name-absolute-p path)
             vulpea-db-sync-directories)
    (let ((path (file-truename path))
          (ignore-case (memq system-type '(windows-nt ms-dos cygwin))))
      (seq-some
       (lambda (dir)
         (string-prefix-p (file-name-as-directory (file-truename dir))
                          path ignore-case))
       vulpea-db-sync-directories))))

(defun vulpea-db-sync--cleanup-untracked-files (&optional dir)
  "Remove database entries for files outside tracked directories.

Only files within `vulpea-db-sync-directories' should remain in
the database. Files that exist on disk but are outside these
directories will be removed.

This is useful when narrowing `vulpea-db-sync-directories' to a
subdirectory - files outside that subdirectory will be cleaned up.

When DIR is non-nil, only rows under DIR are considered: the scoped
form `vulpea-db-sync-remove-directory' uses to avoid a full pass
over the database.  DIR is matched both as spelled and resolved
through `file-truename', since rows under a symlinked root may
carry either spelling.  A scoped call proceeds even when no sync
directories remain - it only ever touches rows under the directory
that was explicitly removed - whereas the full pass does nothing
then, refusing to read an unconfigured setup as \"nothing is
tracked\".

Rows keyed by a non-canonical path are not reached from here, because
`vulpea-db--forget-file' matches the canonical spelling.  Unlike its
sibling cleanups this one does not purge them itself, so it relies on
running after `vulpea-db-sync--purge-denormalized-rows', as it does in
the startup scan.

Returns count of removed files."
  (if (and (null vulpea-db-sync-directories) (null dir))
      0  ; No cleanup if no directories configured
    (let* ((db (vulpea-db))
           (prefixes
            (when dir
              (delete-dups
               (list (vulpea-db-sync--normalize-directory dir)
                     (vulpea-db-sync--normalize-directory
                      (file-truename dir))))))
           (all-paths (mapcar #'car (emacsql db [:select path :from files])))
           (vulpea-db--pending-removal-announcements nil)
           (removed 0))
      (vulpea-db--with-transaction db
        (dolist (path all-paths)
          (when (and (or (null prefixes)
                         (seq-some (lambda (prefix)
                                     (vulpea-db-sync--under-directory-p
                                      path prefix))
                                   prefixes))
                     (not (vulpea-db-sync-tracked-file-p path)))
            (vulpea-db--forget-file path)
            (setq removed (1+ removed)))))
      (vulpea-db--flush-removal-announcements)
      (when (> removed 0)
        (vulpea-db-sync--message "Vulpea: Removed %d untracked file%s from database"
                                 removed (if (= removed 1) "" "s")))
      removed)))

;;; Dir-Locals Tracking
;;
;; Extraction output can depend on dir-locals (the `find-file' and
;; `temp-buffer' parse methods apply them while parsing, and an
;; extractor may declare :reads-dir-locals), so editing a
;; `.dir-locals.el' leaves the database stale.  Both watch backends
;; already deliver events for these files; the handlers below track
;; their content hashes (always) and force re-index the affected
;; subtree on a real change (gated by
;; `vulpea-db-sync-reindex-on-dir-locals-change').  The startup scan
;; diffs the hashes too, catching edits made while Emacs was closed.

(defconst vulpea-db-sync--dir-locals-names
  (list dir-locals-file ".dir-locals-2.el")
  "File names Emacs reads directory-local variables from.")

(defun vulpea-db-sync--dir-locals-file-p (path)
  "Return non-nil when PATH names a tracked dir-locals file.

Follows the same hidden-directory convention as
`vulpea-db-sync--org-file-p': a dir-locals file inside a hidden
directory governs no indexed files, so it is not tracked."
  (and path
       (member (file-name-nondirectory path)
               vulpea-db-sync--dir-locals-names)
       (not (string-match-p "/\\." (or (file-name-directory path) "")))
       t))

(defun vulpea-db-sync--dir-locals-reaction-p ()
  "Return non-nil when a dir-locals change should trigger re-indexing.

Implements `vulpea-db-sync-reindex-on-dir-locals-change': with the
default `auto', the reaction is on when extraction can see
dir-locals - the parse method is `find-file' or `temp-buffer' (the
per-file `org-mode' rerun hacks local variables since Emacs 26, so
both apply dir-locals while parsing; only `single-temp-buffer' never
does), or a registered extractor declares :reads-dir-locals t.
Evaluated at event time, so flipping the parse method or registering
an extractor mid-session takes effect immediately."
  (pcase vulpea-db-sync-reindex-on-dir-locals-change
    ('auto (and (or (memq vulpea-db-parse-method '(find-file temp-buffer))
                    (seq-some #'vulpea-extractor-reads-dir-locals-p
                              vulpea-db--extractors))
                t))
    (value (and value t))))

(defun vulpea-db-sync--list-dir-locals-files (dir)
  "List dir-locals files in DIR recursively.

Files under hidden directories are excluded, mirroring
`vulpea-db-sync--list-org-files'."
  (let ((dir (expand-file-name dir)))
    (when (file-directory-p dir)
      (mapcar #'vulpea-db-normalize-path
              (seq-filter #'vulpea-db-sync--dir-locals-file-p
                          (directory-files-recursively
                           dir
                           (concat "\\`"
                                   (regexp-opt vulpea-db-sync--dir-locals-names)
                                   "\\'")))))))

(defun vulpea-db-sync--dir-locals-update-hash (path)
  "Record the current content hash of the dir-locals file at PATH.

Returns the kind of change relative to the stored state: `new' when
PATH was not tracked before, `changed' when its content hash
differs, nil when the content is unchanged (a stamp-only difference
refreshes the stored row silently) or PATH does not exist."
  (let ((attrs (file-attributes path)))
    (when attrs
      (let* ((stored (vulpea-db--get-dir-locals-hash path))
             (mtime (float-time (file-attribute-modification-time attrs)))
             (size (file-attribute-size attrs)))
        (if (and stored
                 (equal (plist-get stored :mtime) mtime)
                 (equal (plist-get stored :size) size))
            ;; Stamp unchanged: same content, skip hashing
            nil
          (let ((hash (with-temp-buffer
                        (insert-file-contents path)
                        (secure-hash 'sha256 (current-buffer)))))
            (vulpea-db--update-dir-locals-hash path hash mtime size)
            (cond
             ((null stored) 'new)
             ((equal (plist-get stored :hash) hash) nil)
             (t 'changed))))))))

(defun vulpea-db-sync--dir-locals-react (dir change)
  "Force re-index org files under DIR after a dir-locals CHANGE.

Does nothing when the reaction is gated off (see
`vulpea-db-sync-reindex-on-dir-locals-change'), when DIR no longer
exists (a removed subtree has nothing left to re-index; the event
for its dir-locals file may arrive after the directory is gone), or
when no org files live under DIR.  CHANGE is `new', `changed' or
`deleted' and only affects the wording of the announcement.

With autosync enabled the files are force-enqueued through the
regular update queue: reactions fire inside process filters,
sentinels and timers, where re-indexing a subtree synchronously
would freeze Emacs with quits inhibited.  Without autosync (manual
scans) the re-index runs synchronously via
`vulpea-db-sync-update-directory', like any force scan.

The announcement is a plain `message', not subject to
`vulpea-db-sync-verbose': the users this serves run slow parse
methods and should know why indexing kicked off."
  (when (and (vulpea-db-sync--dir-locals-reaction-p)
             (file-directory-p dir))
    (let* ((files (vulpea-db-sync--list-org-files dir))
           (count (length files)))
      (when (> count 0)
        (message "Vulpea: dir-locals %s under %s, re-indexing %d file%s..."
                 (pcase change
                   ('new "created")
                   ('deleted "removed")
                   (_ "changed"))
                 (abbreviate-file-name (directory-file-name dir))
                 count
                 (if (= count 1) "" "s"))
        (if vulpea-db-autosync-mode
            (dolist (file files)
              (vulpea-db-sync--enqueue file 'force))
          (vulpea-db-sync-update-directory dir 'force))))))

(defun vulpea-db-sync--handle-dir-locals-event (path)
  "Handle a watcher event for the dir-locals file at PATH.

Creations, edits, touches, deletions and renames all land here; the
stored content hash decides what actually happened.  The hash is
always tracked - only the re-index reaction is gated by
`vulpea-db-sync-reindex-on-dir-locals-change'."
  (setq path (vulpea-db-sync--configured-path
              (vulpea-db-normalize-path path)))
  (let ((change
         (if (file-exists-p path)
             (vulpea-db-sync--dir-locals-update-hash path)
           (when (vulpea-db--get-dir-locals-hash path)
             (vulpea-db--delete-dir-locals-hash path)
             'deleted))))
    (when change
      ;; Establish the tracking baseline: rows written by live events
      ;; are real prior state, and a first-ever scan must diff against
      ;; them instead of quietly absorbing an offline edit as baseline
      ;; noise (possible when no scan ran before, e.g.
      ;; `vulpea-db-sync-scan-on-enable' nil)
      (vulpea-db--register-schema (vulpea-db) 'dir-locals-tracking 1)
      (vulpea-db-sync--dir-locals-react (file-name-directory path) change))))

(defun vulpea-db-sync--dir-locals-candidate-dirs (files)
  "Return directories whose dir-locals files may affect FILES.

The directories of FILES plus all their ancestors up to (and
including) the containing entry of `vulpea-db-sync-directories'.
All returned paths carry a trailing slash.  Roots and file paths are
canonicalized with `vulpea-db-normalize-path' so an NFD-typed root
string on macOS still matches the NFC paths scans produce."
  (let ((roots (mapcar (lambda (dir)
                         (vulpea-db-normalize-path
                          (file-name-as-directory (expand-file-name dir))))
                       vulpea-db-sync-directories))
        (seen (make-hash-table :test 'equal))
        (seen-as-given (make-hash-table :test 'equal))
        result)
    (dolist (file files)
      ;; Files of one directory share its spelling up to the last
      ;; slash.  Only the first of them is expanded: the file name
      ;; functions consult `file-name-handler-alist' on every call,
      ;; which over a whole scan costs more than the rest of the walk.
      (let ((end (length file)))
        (while (and (> end 0) (/= (aref file (1- end)) ?/))
          (setq end (1- end)))
        (let ((as-given (substring file 0 end)))
          (unless (gethash as-given seen-as-given)
            (puthash as-given t seen-as-given)
            (let ((dir (vulpea-db-normalize-path
                        (file-name-directory (expand-file-name file)))))
              (while (and dir
                          (not (gethash dir seen))
                          (seq-some (lambda (root) (string-prefix-p root dir))
                                    roots))
                (puthash dir t seen)
                (push dir result)
                (setq dir (file-name-directory (directory-file-name dir)))))))))
    result))

(defun vulpea-db-sync--dir-locals-baseline-p ()
  "Return non-nil once dir-locals tracking has an established baseline."
  (caar (emacsql (vulpea-db)
                 [:select [version] :from schema-registry
                  :where (= name "dir-locals-tracking")])))

(defun vulpea-db-sync--check-dir-locals (files)
  "Diff dir-locals files affecting FILES against their stored hashes.

FILES is the list of org files a scan found; the dir-locals files
checked are those in the directories of FILES and their ancestors up
to the containing sync root.  Hashes are always recorded; on a real
difference the affected subtree is force re-indexed via
`vulpea-db-sync--dir-locals-react' (itself gated by
`vulpea-db-sync-reindex-on-dir-locals-change').  Returns the list of
dir-locals paths that changed.

The very first run only establishes a baseline without reacting:
\"existed all along\" cannot be told apart from \"created before
tracking started\", and reacting would force a redundant second pass
over every fresh database.  Tracked rows whose file is gone are
dropped - with a reaction when the file lived under a sync root
\(deleted while Emacs was closed; kept when the root is unreachable),
silently when the row is out of
scope entirely (sync directories narrowed).

Called from the startup scan, `vulpea-db-sync-full-scan' and the
polling backend; live file watchers react through
`vulpea-db-sync--handle-dir-locals-event' instead."
  (when vulpea-db-sync-directories
    (let ((baseline (vulpea-db-sync--dir-locals-baseline-p))
          (on-disk (make-hash-table :test 'equal))
          changes)
      ;; Discover dir-locals files affecting FILES and diff their hashes
      (dolist (dir (vulpea-db-sync--dir-locals-candidate-dirs files))
        (dolist (name vulpea-db-sync--dir-locals-names)
          (let ((path (vulpea-db-normalize-path (expand-file-name name dir))))
            (when (and (vulpea-db-sync--dir-locals-file-p path)
                       (file-exists-p path))
              (puthash path t on-disk)
              (when-let* ((change (vulpea-db-sync--dir-locals-update-hash path)))
                (push (cons path change) changes))))))
      ;; Tracked rows not seen above: deleted while Emacs was closed,
      ;; or out of scope.  Rows whose file still exists but currently
      ;; has no org files under it are kept - the next change there is
      ;; then diffed against the correct state.
      (dolist (path (vulpea-db--dir-locals-paths))
        (unless (gethash path on-disk)
          (cond
           ((not (vulpea-db-sync-tracked-file-p path))
            (vulpea-db--delete-dir-locals-hash path))
           ((file-exists-p path))
           ;; An unreachable root says nothing about its files.  Losing
           ;; the hash would re-index the whole root when it is back
           ((vulpea-db-sync--drop-unlisted (list path))
            (vulpea-db--delete-dir-locals-hash path)
            (push (cons path 'deleted) changes)))))
      (if (not baseline)
          (progn
            (vulpea-db--register-schema (vulpea-db) 'dir-locals-tracking 1)
            nil)
        (pcase-dolist (`(,path . ,change) changes)
          (vulpea-db-sync--dir-locals-react
           (file-name-directory path) change))
        (mapcar #'car changes)))))

;;; Manual Update

(defun vulpea-db-sync--register-org-ids-from-rows (rows)
  "Register with `org-id' the ids in ROWS it lacks or knows elsewhere.
ROWS are (id path) lists from the notes table.  One lookup per id, a
write only for the drift.  Returns the number of ids registered.
While org scans for ids nothing is registered and the drift is left
to the next scan, see `vulpea-db--org-id-prepare'."
  (let ((registered 0))
    (when (and rows org-id-track-globally (vulpea-db--org-id-prepare))
      (let ((missing (make-hash-table :test #'equal)))
        (pcase-dolist (`(,id ,path) rows)
          (unless (equal (gethash id org-id-locations)
                         (vulpea-db--org-id-abbreviate path))
            (push id (gethash path missing))))
        (maphash (lambda (path ids)
                   (vulpea-db--register-id-locations ids path)
                   (setq registered (+ registered (length ids))))
                 missing)))
    registered))

(defun vulpea-db-sync--register-org-ids-for (paths)
  "Register with `org-id' whatever it is missing for PATHS.

For files a scan skipped as unchanged: indexing registers the ids it
reads, and a skipped file is not read, so a session whose org-id
index fell behind (a crash, another Emacs saving its own copy, a
moved `org-id-locations-file') would never get those ids back.  One
query for the whole batch, then
`vulpea-db-sync--register-org-ids-from-rows'.  Errors are contained:
org-id is a convenience next to the database and must not cost a
batch its update."
  (when (and paths org-id-track-globally)
    (condition-case err
        (vulpea-db-sync--register-org-ids-from-rows
         (vulpea-db--select
          (concat "SELECT id, path FROM notes WHERE path IN "
                  (vulpea-db--sql-list paths))))
      (error
       (message "Vulpea: org-id registration failed: %s"
                (error-message-string err))))))

;;;###autoload
(defun vulpea-db-register-org-ids ()
  "Register with `org-id' every note in the database it does not know.

Indexing a file registers the ids it holds, and only the files vulpea
reads are indexed: a tree indexed in an earlier session reports every
file unchanged, so nothing is registered for it.  `org-id-locations'
is a separate index that org saves only when Emacs exits.  A killed
session loses what it registered, two sessions on one vault overwrite
each other's file at exit, and a moved or missing
`org-id-locations-file' loses everything.  The symptom is one-sided:
`vulpea-find' finds a note that an `id:' link cannot follow.

A scan repairs this as it goes: every batch registers what org-id is
missing for the files it skipped as unchanged, so the initial scan of
`vulpea-db-autosync-mode' and `vulpea-db-sync-full-scan' both leave
org-id complete.  This command does the same for the whole database
at once, for a session that scanned nothing
\(`vulpea-db-sync-scan-on-enable' nil) or to repair by hand.  Nothing
is parsed: one query, one lookup per id, and a write only for the
drift.  Returns the number of ids registered."
  (interactive)
  (let ((registered
         (vulpea-db-sync--register-org-ids-from-rows
          (emacsql (vulpea-db) [:select [id path] :from notes]))))
    (when (called-interactively-p 'interactive)
      (message "Vulpea: registered %d id%s with org-id"
               registered (if (= registered 1) "" "s")))
    registered))

;;;###autoload
(defun vulpea-db-sync-full-scan (&optional arg)
  "Manually scan all sync directories for change.

This is useful when `vulpea-db-sync-scan-on-enable' is nil and you need
to detect external changes (e.g., after git pull, Dropbox sync).

ARG controls scan behavior:

Interactive use:
- No prefix: Smart detection (only updates changed files)
- \\[universal-argument]: FORCE scan (re-index everything)

Programmatic use:
- nil: Smart detection
- \\='force or non-nil: Force re-index

FORCE scan ignores change detection and re-indexes all files. Use FORCE
when changing configuration like `vulpea-db-index-heading-level'.

Examples:
  (vulpea-db-sync-full-scan)             ; smart detection
  (vulpea-db-sync-full-scan \\='force)   ; force re-index

Also performs cleanup of:
- Deleted files (no longer exist on disk)
- Untracked files (outside `vulpea-db-sync-directories')

An unreachable sync directory is reported and skipped."
  (interactive "P")
  (unless vulpea-db-sync-directories
    (user-error "No sync directories configured. Set `vulpea-db-sync-directories'"))

  ;; Decode argument (handle both prefix args and symbols)
  (let ((force (or (eq arg 'force) arg))
        (roots (vulpea-db-sync--reachable-roots 'again)))

    ;; Cleanup deleted and untracked files
    (vulpea-db-sync--cleanup-deleted-files)
    (vulpea-db-sync--cleanup-untracked-files)

    (vulpea-db-sync--with-one-warning
      ;; Refresh dir-locals hashes.  During a FORCE scan the reaction is
      ;; suppressed: everything is about to be re-indexed anyway, a
      ;; per-subtree pass on top would only duplicate work
      (let ((vulpea-db-sync-reindex-on-dir-locals-change
             (if force nil vulpea-db-sync-reindex-on-dir-locals-change)))
        (vulpea-db-sync--check-dir-locals
         (mapcan #'vulpea-db-sync--list-org-files roots)))

      ;; Scan directories
      (if force
          (progn
            (vulpea-db-sync--message "Vulpea: Starting FORCE scan (re-indexing all files)...")
            (dolist (dir roots)
              (vulpea-db-sync-update-directory dir 'force)))
        ;; Smart detection
        (dolist (dir roots)
          (vulpea-db-sync-update-directory dir))))))

(defun vulpea-db-sync-update-file (path)
  "Manually update database for file at PATH.

If autosync is enabled, queues the update asynchronously.
Otherwise, updates immediately.

The update is forced: reaching for this command means the database
should re-read the file, so the unchanged-content check that would
silently skip it does not apply.

Called interactively with autosync enabled, the summary of the sync
is shown when the update lands, as for a sync of several files."
  (interactive (list (buffer-file-name)))
  (if vulpea-db-autosync-mode
      (progn
        (vulpea-db-sync--enqueue path 'force)
        ;; Queueing is all the command does here: the summary is its
        ;; only answer, and a sync of one file shows none unless
        ;; announced
        (when (called-interactively-p 'any)
          (setq vulpea-db-sync--announced t)))
    (vulpea-db-update-file path)))

(defun vulpea-db-sync-update-directory (dir &optional force)
  "Update database for all org files in DIR recursively.

Only updates files that have actually changed (by checking mtime/size/hash).
Files in hidden directories (paths containing /.) are excluded.

With optional FORCE argument, bypass change detection and re-index all files.
This is useful when changing configuration like `vulpea-db-index-heading-level'.

FORCE processing is synchronous/blocking, unless both
`vulpea-db-autosync-mode' and `vulpea-db-async-extraction' are
enabled - then forced files flow through the queue and the
extraction worker like any other change, keeping parser-epoch and
settings migrations from freezing the session."
  (interactive "DDirectory: ")
  ;; A force scan usually follows a settings change; make sure a live
  ;; worker extracts with the new values, not the ones it saw at spawn
  (when force
    (vulpea-db-worker-refresh-settings))
  (let ((files (vulpea-db-sync--list-org-files dir)))
    (if (and vulpea-db-autosync-mode
             (not vulpea-db-sync--blocking)
             (or (not force) vulpea-db-async-extraction))
        ;; Async mode: queue all files (smart detection in queue
        ;; processing; forced entries carry their mark)
        (progn
          ;; Reset counters for fresh sync
          (setq vulpea-db-sync--queue-total 0
                vulpea-db-sync--processed-total 0
                vulpea-db-sync--updated-total 0
                vulpea-db-sync--failed-total 0)
          (dolist (file files)
            (vulpea-db-sync--enqueue file force)))
      ;; Sync mode: use smart detection or force
      (vulpea-db-sync--with-one-warning
        (let ((db (vulpea-db))
              (updated 0)
              (unchanged 0)
              (failed 0)
              (unchanged-paths nil)
              (total (length files))
              (processed 0))
          (if force
              (vulpea-db-sync--message "Vulpea: FORCE syncing %d file%s (re-indexing all)..."
                                       total (if (= total 1) "" "s"))
            (vulpea-db-sync--message "Vulpea: Syncing %d file%s..." total (if (= total 1) "" "s")))

          ;; Fetch all file hashes in one query for smart detection (huge speedup)
          (let ((hash-cache (unless force
                              (vulpea-db--get-file-hashes files))))
            (vulpea-db-sync--flushing-deferred-claimants
              (vulpea-db--with-transaction db
                (dolist (file files)
                  (condition-case err
                      (progn
                        (if force
                            ;; Force mode: always update
                            (progn
                              (vulpea-db-update-file file)
                              (setq updated (1+ updated)))
                          ;; Smart detection mode with hash cache
                          (if (vulpea-db-sync--update-file-if-changed file hash-cache)
                              (setq updated (1+ updated))
                            (setq unchanged (1+ unchanged))
                            (push file unchanged-paths)))
                        (remhash file vulpea-db-sync--not-indexed))
                    (error
                     (setq failed (1+ failed))
                     (puthash file t vulpea-db-sync--not-indexed)
                     (message "Vulpea: Error updating %s: %s"
                              file (error-message-string err))))
                  (setq processed (1+ processed))
                  ;; Report progress at intervals
                  (when (and vulpea-db-sync-progress-interval
                             (> total vulpea-db-sync-progress-interval)
                             (zerop (mod processed vulpea-db-sync-progress-interval)))
                    (vulpea-db-sync--message "Vulpea: Progress: %d/%d files (%s)"
                                             processed total
                                             (vulpea-db-sync--format-counts
                                              updated unchanged failed))))))
            ;; Skipped files were not read, so nothing registered their
            ;; ids with org-id; put back what it is missing.
            (vulpea-db-sync--register-org-ids-for unchanged-paths)
            (vulpea-db-sync--message "Vulpea: Checked %d file%s (%s)"
                                     (+ updated unchanged failed)
                                     (if (= (+ updated unchanged failed) 1) "" "s")
                                     (vulpea-db-sync--format-counts
                                      updated unchanged failed))))))))

(defun vulpea-db-sync--wait-for-worker ()
  "Wait for the extraction worker to finish its work.

Everything `vulpea-db-worker-busy-p' counts has to land: requests in
flight, results waiting to be applied, files waiting for the
synchronous fallback and files of a dead worker waiting to be queued
again.  Process output and timers run meanwhile.  The sync queue is
held: its files are indexed in this session right after, and sending
them to the worker would only make the wait longer."
  (when (vulpea-db-worker-busy-p)
    ;; The queue's timers leave it alone while it counts as processing
    (let ((vulpea-db-sync--processing t))
      (while (vulpea-db-worker-busy-p)
        (accept-process-output nil 0.05)))))

(defconst vulpea-db-sync--drain-max-stalls 20
  "Passes without progress after which draining the queue gives up.
A pass that cannot take the write lock within the busy timeout puts
its batch back, so this many in a row means the database stays
locked.")

(defun vulpea-db-sync--drain-queue ()
  "Index every file in the sync queue in this session.
Batches go through `vulpea-db-sync--process-queue' as usual, forced
entries included, only without the extraction worker.  Signals a
`user-error' when the queue stops shrinking: the database stays
locked (see `vulpea-db-sync--drain-max-stalls'), and the caller must
not go on as if it were current."
  (let ((vulpea-db-async-extraction nil)
        (stalls 0))
    (while vulpea-db-sync--queue
      (let ((before (length vulpea-db-sync--queue)))
        (vulpea-db-sync--process-queue)
        (if (< (length vulpea-db-sync--queue) before)
            (setq stalls 0)
          (setq stalls (1+ stalls))
          (when (>= stalls vulpea-db-sync--drain-max-stalls)
            (user-error "Vulpea: %d file%s could not be indexed, the database stays locked"
                        (length vulpea-db-sync--queue)
                        (if (= (length vulpea-db-sync--queue) 1) "" "s"))))))))

(defun vulpea-db-sync--scan-in-session ()
  "Index what changed on disk under `vulpea-db-sync-directories' here.
Like `vulpea-db-sync-full-scan' with change detection, except that
rows of files outside the sync directories are kept (only deleted
files are forgotten), and directories that do not exist are skipped."
  (let ((dirs (seq-filter #'vulpea-db-sync--reachable-p
                          vulpea-db-sync-directories)))
    (vulpea-db-sync--cleanup-deleted-files)
    (vulpea-db-sync--check-dir-locals
     (mapcan #'vulpea-db-sync--list-org-files dirs))
    (let ((vulpea-db-sync--blocking t))
      (dolist (dir dirs)
        (vulpea-db-sync-update-directory dir)))))

;;;###autoload
(defun vulpea-db-sync-catch-up ()
  "Bring the database up to date with the files on disk, and wait.

For code that reads the database and must see every change made to
the files, wherever it came from, such as a script in a fresh `emacs
--batch'.  Autosync works from timers, process output and the
extraction worker, and none of them run while Lisp code is busy, so a
script that queries right after enabling `vulpea-db-autosync-mode'
reads the database as the last session left it, startup scan or not.
Without the mode, changes made outside Emacs are not picked up at
all.

When this returns, the database matches the files under
`vulpea-db-sync-directories': new and changed files are indexed,
deleted ones are forgotten, and files queued for a forced re-index
\(after a schema or settings change) are re-read.  The work runs in
this session, with the mode on or off:

1. What the extraction worker holds is waited for, so none of its
   results land later.  A hung worker is waited for until
   `vulpea-db-worker-hang-timeout' restarts it.
2. Files in the sync queue are indexed.
3. Every existing sync directory is scanned with the usual change
   detection, unchanged files costing a stat and no parse.  Unlike
   `vulpea-db-sync-full-scan', rows of files outside the sync
   directories are kept: a script may index notes of its own.
4. Files the scan queued (under autosync a changed dir-locals file
   queues its subtree) are indexed.

Signals a `user-error' when the database stays locked, and when
called while the sync queue is processing a batch, where none of this
can run."
  (when vulpea-db-sync--processing
    (user-error "Vulpea: cannot catch up while the sync queue is processing"))
  (vulpea-db-sync--with-one-warning
    (vulpea-db-sync--wait-for-worker)
    ;; The worker could not end its sync while the queue was held, and
    ;; with nothing queued the draining below does not end it either
    (vulpea-db-sync--end-run-if-drained)
    ;; Queued work goes first: after a schema change the queue holds
    ;; every file for a forced re-index, and a scan ahead of it would
    ;; index them all twice
    (vulpea-db-sync--drain-queue)
    (vulpea-db-sync--scan-in-session)
    (vulpea-db-sync--drain-queue)))

;;; Directory Management
;;
;; `vulpea-db-autosync-mode' snapshots `vulpea-db-sync-directories'
;; when it starts: fswatch receives the roots as command-line
;; arguments, filenotify watchers are created per directory, and the
;; polling cache is seeded from the list.  Editing the variable while
;; the mode runs therefore changes nothing until the mode is toggled,
;; which rescans everything.  The two commands below edit the list
;; and apply the change to the running watch, scoping all work to the
;; affected directory.

(defun vulpea-db-sync--unwatch-root (dir)
  "Dismantle the filenotify watchers of the sync root DIR.

Watches on a symlinked root land on its truename (see
`vulpea-db-sync--watch-directory'), so the truename spelling is
unwatched too when it differs."
  (vulpea-db-sync--unwatch-directory dir)
  (let ((true (file-name-as-directory (file-truename dir))))
    (unless (equal true dir)
      (vulpea-db-sync--unwatch-directory true))))

(defun vulpea-db-sync--watch-added-directory (dir)
  "Extend the running watch to cover DIR, just added to the sync list.

`vulpea-db-sync-directories' must already contain DIR.  With fswatch
as the backend (running, or about to be respawned by its sentinel)
the process is relaunched with the extended argument list.  With the
filenotify or polling backends only DIR is added: watchers for its
tree, plus cached file attributes when polling.  When no backend is
running at all - the mode was enabled with an empty directory
list - external monitoring starts fresh, as on mode activation."
  (cond
   ((or vulpea-db-sync--fswatch-process
        vulpea-db-sync--fswatch-restart-timer)
    (vulpea-db-sync--restart-fswatch))
   ((or vulpea-db-sync--watchers vulpea-db-sync--poll-timer)
    (vulpea-db-sync--watch-directory dir 'root)
    (when vulpea-db-sync--poll-timer
      (vulpea-db-sync--update-file-attributes-cache (list dir))))
   (t
    (vulpea-db-sync--setup-external-monitoring)
    ;; Mirror `vulpea-db-sync--start': filenotify watchers only when
    ;; fswatch did not take over (it already monitors everything)
    (unless vulpea-db-sync--fswatch-process
      (vulpea-db-sync--watch-directory dir 'root)))))

(defun vulpea-db-sync--unwatch-removed-directory (dir)
  "Stop the running watch from covering DIR, removed from the sync list.

`vulpea-db-sync-directories' must already lack DIR.  With fswatch as
the backend the process is relaunched with the narrowed argument
list, which with no directories left amounts to stopping it.  With
the filenotify or polling backends DIR's watchers are dismantled and
its cached file attributes dropped - unless a remaining entry still
covers DIR, which keeps everything in place.  A remaining entry
nested under DIR is re-watched, since dismantling DIR's tree took
its watchers down with it.  With no directories left external
monitoring stops entirely; the polling timer in particular must not
fire over an empty list."
  (cond
   ((or vulpea-db-sync--fswatch-process
        vulpea-db-sync--fswatch-restart-timer)
    (vulpea-db-sync--restart-fswatch))
   ((null vulpea-db-sync-directories)
    (vulpea-db-sync--unwatch-root dir)
    (vulpea-db-sync--stop-external-monitoring))
   (t
    (unless (vulpea-db-sync-tracked-file-p dir)
      (vulpea-db-sync--unwatch-root dir)
      ;; Bring back the watchers of remaining roots nested under DIR
      (dolist (entry vulpea-db-sync-directories)
        (when (vulpea-db-sync--under-directory-p
               (vulpea-db-sync--normalize-directory entry) dir)
          (vulpea-db-sync--watch-directory (expand-file-name entry) 'root))))
    (when vulpea-db-sync--poll-timer
      (let (stale)
        (maphash (lambda (path _)
                   (when (and (vulpea-db-sync--under-directory-p path dir)
                              (not (vulpea-db-sync-tracked-file-p path)))
                     (push path stale)))
                 vulpea-db-sync--file-attributes)
        (dolist (path stale)
          (remhash path vulpea-db-sync--file-attributes)))))))

;;;###autoload
(defun vulpea-db-sync-add-directory (dir)
  "Add DIR to `vulpea-db-sync-directories' and start watching it.

DIR is stored in normalized form - expanded, with a trailing
slash - and appended to the end of the list: the first entry is
where a note created outside every corpus lands, and adding a
directory must not silently change that.  When DIR is already
present under any spelling, nothing happens.

With `vulpea-db-autosync-mode' enabled the change applies to the
running watch immediately - no mode toggle, no full rescan.  The
backend starts covering DIR, and DIR's files are indexed with the
usual change detection.  Without autosync only the variable
changes.

Returns the normalized directory, or nil when it was already
present."
  (interactive (list (read-directory-name "Add sync directory: " nil nil t)))
  (let ((dir (vulpea-db-sync--normalize-directory dir)))
    (if (seq-some (lambda (entry)
                    (vulpea-db-sync--same-directory-p entry dir))
                  vulpea-db-sync-directories)
        (progn
          (vulpea-db-sync--message "Vulpea: %s is already a sync directory"
                                   (abbreviate-file-name dir))
          nil)
      ;; Append, never prepend: the head of the list catches notes
      ;; created outside every corpus
      (setq vulpea-db-sync-directories
            (append vulpea-db-sync-directories (list dir)))
      (when vulpea-db-autosync-mode
        (vulpea-db-sync--watch-added-directory dir)
        (when (file-directory-p dir)
          ;; Baseline the tree's dir-locals hashes with the reaction
          ;; suppressed: everything under DIR is about to be indexed
          ;; anyway (same reasoning as the FORCE branch of
          ;; `vulpea-db-sync-full-scan')
          (let ((vulpea-db-sync-reindex-on-dir-locals-change nil))
            (vulpea-db-sync--check-dir-locals
             (vulpea-db-sync--list-org-files dir)))
          (vulpea-db-sync-update-directory dir)))
      (vulpea-db-sync--message "Vulpea: added %s to sync directories"
                               (abbreviate-file-name dir))
      dir)))

;;;###autoload
(defun vulpea-db-sync-remove-directory (dir)
  "Remove DIR from `vulpea-db-sync-directories' and stop watching it.

DIR is matched against the configured entries in normalized form,
so any spelling of the same directory works.  When DIR is not
present, nothing happens.

With `vulpea-db-autosync-mode' enabled the change applies to the
running watch immediately - no mode toggle, no full rescan.  The
backend stops covering DIR, queued updates under DIR are dropped,
and database rows for files no longer under any sync directory are
removed.  A directory still covered by a remaining entry - removing
a parent while a nested root stays configured - keeps its watchers
and rows.  Without autosync only the variable changes; stale rows
are then cleaned up by the next activation scan or by
`vulpea-db-sync-full-scan'.

Returns the normalized directory, or nil when it was not present."
  (interactive (list (read-directory-name "Remove sync directory: ")))
  (let ((dir (vulpea-db-sync--normalize-directory dir)))
    (if (not (seq-some (lambda (entry)
                         (vulpea-db-sync--same-directory-p entry dir))
                       vulpea-db-sync-directories))
        (progn
          (vulpea-db-sync--message "Vulpea: %s is not a sync directory"
                                   (abbreviate-file-name dir))
          nil)
      (setq vulpea-db-sync-directories
            (seq-remove (lambda (entry)
                          (vulpea-db-sync--same-directory-p entry dir))
                        vulpea-db-sync-directories))
      (when vulpea-db-autosync-mode
        (vulpea-db-sync--unwatch-removed-directory dir)
        (vulpea-db-sync--purge-queue-under dir)
        (vulpea-db-sync--cleanup-untracked-files dir)
        ;; Dir-locals rows under DIR are out of scope now; dropping
        ;; them here saves the next scan the silent prune
        (dolist (path (vulpea-db--dir-locals-paths))
          (when (and (vulpea-db-sync--under-directory-p path dir)
                     (not (vulpea-db-sync-tracked-file-p path)))
            (vulpea-db--delete-dir-locals-hash path))))
      (vulpea-db-sync--message "Vulpea: removed %s from sync directories"
                               (abbreviate-file-name dir))
      dir)))

;;; External Monitoring

(defun vulpea-db-sync--setup-external-monitoring ()
  "Setup external file monitoring based on `vulpea-db-sync-external-method'."
  (pcase vulpea-db-sync-external-method
    ('auto
     (if (executable-find "fswatch")
         (vulpea-db-sync--setup-fswatch)
       (message "Vulpea: fswatch not found, using polling for external changes")
       (vulpea-db-sync--setup-polling)))
    ('fswatch
     (if (executable-find "fswatch")
         (vulpea-db-sync--setup-fswatch)
       (user-error "Vulpea: fswatch is not available. Install it or use 'auto or 'poll")))
    ('poll
     (vulpea-db-sync--setup-polling))
    (_ nil)))

(defun vulpea-db-sync--stop-external-monitoring ()
  "Stop all external file monitoring."
  ;; Cancel a respawn the sentinel may have already scheduled
  (when vulpea-db-sync--fswatch-restart-timer
    (cancel-timer vulpea-db-sync--fswatch-restart-timer)
    (setq vulpea-db-sync--fswatch-restart-timer nil))

  ;; Stop fswatch process
  (when vulpea-db-sync--fswatch-process
    ;; Suppress the sentinel's auto-restart: killing the process below
    ;; would otherwise schedule a respawn that fires after this stop,
    ;; resurrecting the watcher with whatever configuration is current
    ;; at that point.
    (set-process-sentinel vulpea-db-sync--fswatch-process #'ignore)
    (when (process-live-p vulpea-db-sync--fswatch-process)
      (delete-process vulpea-db-sync--fswatch-process))
    (setq vulpea-db-sync--fswatch-process nil))

  ;; Clear fswatch buffer and reset path-style auto-detection
  (setq vulpea-db-sync--fswatch-buffer "")
  (setq vulpea-db-sync--fswatch-effective-style nil)
  (setq vulpea-db-sync--fswatch-seen-valid-event nil)

  ;; Forget an fswatch that was given up on: the next start tries it
  ;; again
  (setq vulpea-db-sync--fswatch-failed-starts 0
        vulpea-db-sync--fswatch-complaint nil
        vulpea-db-sync--fswatch-failure nil)

  ;; Stop polling timer
  (when vulpea-db-sync--poll-timer
    (cancel-timer vulpea-db-sync--poll-timer)
    (setq vulpea-db-sync--poll-timer nil))
  ;; A listing still running is dropped when it lands (it checks the
  ;; timer it was started by), so its flag must not block the polls
  ;; of a later start
  (setq vulpea-db-sync--poll-scan-in-progress nil
        vulpea-db-sync--poll-baseline nil
        vulpea-db-sync--poll-cost nil
        vulpea-db-sync--poll-not-before 0)

  ;; Clear file attributes cache
  (clrhash vulpea-db-sync--file-attributes))

(defun vulpea-db-sync--fswatch-latency-args ()
  "Return the `fswatch' arguments that set its latency, or nil.

fswatch reports a change only after its latency, a second by default,
which delays every change made outside Emacs by up to that long.  At
0.1s its default monitors on macOS (FSEvents) and Linux (inotify)
still use no measurable CPU with 100k files watched, and the Windows
monitor only loops over the root directories.  The kqueue monitor, the
default on the BSDs, re-registers every watched file on each turn
of its loop, so turning ten times as often costs real CPU on a large
collection; there fswatch keeps its default.

The value is spelled without a decimal separator: an fswatch built
with NLS reads it in the user's locale, and where the separator is a
comma (sv_SE, de_DE, fr_FR) it rejects \"0.1\" and exits at once."
  (when (memq system-type '(darwin gnu/linux windows-nt cygwin))
    '("--latency" "1e-1")))

(defun vulpea-db-sync--setup-fswatch (&optional retry)
  "Setup file monitoring using fswatch process.

No-op when a process is already running, so repeated calls do not
spawn orphaned `fswatch' processes.  The sentinel clears
`vulpea-db-sync--fswatch-process' before restarting, so legitimate
restarts are unaffected.

RETRY is non-nil when the sentinel restarts a dead fswatch.  Any
other start may run with other arguments or a fixed fswatch, so it
forgets the failed starts counted so far."
  (when (and vulpea-db-sync-directories
             (not vulpea-db-sync--fswatch-process))
    (let ((valid-dirs (mapcar #'expand-file-name
                              (vulpea-db-sync--reachable-roots)))
          ;; The current buffer may visit a file on a lost volume, and
          ;; a process cannot start in a directory that is gone
          (default-directory "/"))

      ;; Only setup fswatch if there are valid directories
      (when valid-dirs
        ;; The Cygwin build of fswatch needs `/cygdrive/' paths; the
        ;; native build (and every non-Windows platform) takes the
        ;; directories as-is.  The check above ran on the native
        ;; paths, so translate only what we hand to the process.
        (let ((command-dirs
               (if (eq (vulpea-db-sync--fswatch-resolve-style) 'cygwin)
                   (mapcar #'vulpea-db-sync--fswatch-to-cygwin-path
                           valid-dirs)
                 valid-dirs)))
          (unless retry
            (setq vulpea-db-sync--fswatch-failed-starts 0
                  vulpea-db-sync--fswatch-failure nil))
          (setq vulpea-db-sync--fswatch-complaint nil
                vulpea-db-sync--fswatch-started-at (float-time))
          (setq vulpea-db-sync--fswatch-process
                (make-process
                 :name "vulpea-fswatch"
                 :buffer (get-buffer-create "*vulpea-fswatch-debug*")
                 :command `("fswatch"
                            "--recursive"
                            ,@(vulpea-db-sync--fswatch-latency-args)
                            "--event=Updated"
                            "--event=Created"
                            "--event=Removed"
                            "--event=Renamed"          ; needed to detect moves (e.g., to trash)
                            "--exclude" "\\.#.*$"      ; exclude auto-save files
                            "--exclude" "#.*#$"        ; exclude backup files
                            "--exclude" ".*~$"         ; exclude backup files
                            "--exclude" "\\.git/"      ; exclude .git directory
                            "--format" "%p|||%f"      ; include event flag with ||| separator
                            ,@command-dirs)
                 :noquery t
                 :filter #'vulpea-db-sync--fswatch-filter
                 :sentinel #'vulpea-db-sync--fswatch-sentinel))
          (vulpea-db-sync--message "Vulpea: Started fswatch monitoring"))))))

(defun vulpea-db-sync--restart-fswatch ()
  "Relaunch fswatch so its arguments match `vulpea-db-sync-directories'.

A running fswatch receives its root list as command-line arguments,
fixed at spawn time, so a directory added or removed at runtime
requires a relaunch.  Only the external process is replaced; the
queue, the timers and the rest of the mode keep running.  With an
empty directory list the relaunch amounts to a stop, since
`vulpea-db-sync--setup-fswatch' does not spawn without directories."
  ;; A respawn scheduled by the sentinel would race the explicit
  ;; relaunch below; it is superseded either way
  (when vulpea-db-sync--fswatch-restart-timer
    (cancel-timer vulpea-db-sync--fswatch-restart-timer)
    (setq vulpea-db-sync--fswatch-restart-timer nil))
  (when vulpea-db-sync--fswatch-process
    ;; Suppress the sentinel's auto-restart: the kill below is not a
    ;; death to recover from
    (set-process-sentinel vulpea-db-sync--fswatch-process #'ignore)
    (when (process-live-p vulpea-db-sync--fswatch-process)
      (delete-process vulpea-db-sync--fswatch-process))
    (setq vulpea-db-sync--fswatch-process nil))
  ;; A partial line from the old process must not prefix the new
  ;; process' output
  (setq vulpea-db-sync--fswatch-buffer "")
  (vulpea-db-sync--setup-fswatch))

(defun vulpea-db-sync--fswatch-normalize-path (path)
  "Canonicalize PATH as reported by fswatch.

On Windows the available fswatch builds report paths in a form that
does not match `expand-file-name' output, so the watched-directory
check below fails and external changes are never synced (see issue
#344).  The MSYS2/mingw build emits an upper-case drive letter and a
backslash before the file name; the Cygwin build prefixes paths with
\"/cygdrive/\".  Normalize both to the forward-slash, lower-case-drive
form vulpea stores in the database.

On all systems the result is passed through
`vulpea-db-normalize-path': fswatch prints raw file-system bytes, so
on macOS names arrive decomposed (NFD) and would otherwise mismatch
the precomposed (NFC) paths produced by filename syscalls."
  (when (and (stringp path) (not (string-empty-p path)))
    (vulpea-db-normalize-path
     (if (not (memq system-type '(windows-nt ms-dos cygwin)))
        path
      (let ((p path))
        ;; /cygdrive/c/... -> c:/...
        (when (string-match "\\`/cygdrive/\\([A-Za-z]\\)/" p)
          (setq p (concat (match-string 1 p) ":/"
                          (substring p (match-end 0)))))
        ;; Backslash separators -> forward slashes.
        (setq p (replace-regexp-in-string "\\\\" "/" p))
        ;; Lower-case the drive letter to match `expand-file-name'.
        (when (string-match "\\`\\([A-Za-z]\\):" p)
          (setq p (concat (downcase (match-string 1 p))
                          (substring p 1))))
        p)))))

(defun vulpea-db-sync--fswatch-path-valid-p (path)
  "Return non-nil if PATH is within a watched directory.

A thin wrapper over `vulpea-db-sync-tracked-file-p', which resolves
symlinks on both sides (fswatch on macOS reports the resolved path,
which would otherwise not match a symlinked `vulpea-db-sync-directories'
entry) and compares case-insensitively on Windows, whose file systems
are case-insensitive and where fswatch may report a different
drive-letter case."
  (vulpea-db-sync-tracked-file-p path))

(defun vulpea-db-sync--fswatch-to-cygwin-path (path)
  "Convert a native Windows PATH to the Cygwin `/cygdrive/' form.

For example \"c:/Users/foo/notes\" becomes
\"/cygdrive/c/Users/foo/notes\".  A PATH with no drive letter is
returned unchanged (with backslashes converted to forward slashes)."
  (let ((p (replace-regexp-in-string "\\\\" "/" path)))
    (if (string-match "\\`\\([A-Za-z]\\):/" p)
        (concat "/cygdrive/" (downcase (match-string 1 p)) "/"
                (substring p (match-end 0)))
      p)))

(defun vulpea-db-sync--fswatch-resolve-style ()
  "Return the effective fswatch path style: `native' or `cygwin'.

Honors `vulpea-db-sync-fswatch-path-style'; in `auto' mode returns the
style detected so far, defaulting to `native' until the Cygwin build is
detected."
  (pcase vulpea-db-sync-fswatch-path-style
    ('native 'native)
    ('cygwin 'cygwin)
    (_ (or vulpea-db-sync--fswatch-effective-style 'native))))

(defun vulpea-db-sync--fswatch-cygwin-error-p (line)
  "Return non-nil when LINE is a Cygwin fswatch path-handling error.

The Cygwin build cannot open native Windows paths and prints an
\"Invalid handle\" error for each one instead of watching it."
  (and (stringp line)
       (string-match-p "Invalid handle" line)))

(defun vulpea-db-sync--fswatch-switch-to-cygwin ()
  "Remember the Cygwin path style and restart fswatch with it.

Used by auto-detection: the Cygwin build of fswatch cannot watch the
native paths vulpea passes, so once its error output is seen the
watcher is restarted with `/cygdrive/' directories instead."
  (setq vulpea-db-sync--fswatch-effective-style 'cygwin)
  (setq vulpea-db-sync--fswatch-buffer "")
  (vulpea-db-sync--message
   "Vulpea: detected Cygwin fswatch, retrying with /cygdrive/ paths")
  (when vulpea-db-sync--fswatch-process
    ;; Suppress the sentinel's auto-restart; we restart explicitly below.
    (set-process-sentinel vulpea-db-sync--fswatch-process #'ignore)
    (when (process-live-p vulpea-db-sync--fswatch-process)
      (delete-process vulpea-db-sync--fswatch-process))
    (setq vulpea-db-sync--fswatch-process nil))
  (vulpea-db-sync--setup-fswatch))

(defun vulpea-db-sync--fswatch-filter (_proc output)
  "Process fswatch OUTPUT.

OUTPUT may contain multiple events separated by newlines.
Handles partial lines by buffering incomplete output."
  ;; Prepend any buffered incomplete line from previous call
  (setq output (concat vulpea-db-sync--fswatch-buffer output))

  ;; Split into lines, keeping track of whether output ends with newline
  (let* ((ends-with-newline (string-suffix-p "\n" output))
         (lines (split-string output "\n" t)))

    ;; If output doesn't end with newline, last line is incomplete - buffer it
    (if ends-with-newline
        (setq vulpea-db-sync--fswatch-buffer "")
      (setq vulpea-db-sync--fswatch-buffer (or (car (last lines)) ""))
      (setq lines (butlast lines)))

    ;; Events carry the separator of the output format; anything else
    ;; is fswatch saying what is wrong
    (unless vulpea-db-sync--fswatch-complaint
      (when-let* ((line (seq-find (lambda (line)
                                    (not (string-search "|||" line)))
                                  lines)))
        (setq vulpea-db-sync--fswatch-complaint (string-trim line))))

    (if (and (eq vulpea-db-sync-fswatch-path-style 'auto)
             (not vulpea-db-sync--fswatch-seen-valid-event)
             (not (eq vulpea-db-sync--fswatch-effective-style 'cygwin))
             (seq-some #'vulpea-db-sync--fswatch-cygwin-error-p lines))
        ;; The Cygwin build cannot watch the native paths we passed and
        ;; only emits errors; switch path style and restart instead of
        ;; processing this batch.
        (vulpea-db-sync--fswatch-switch-to-cygwin)
      ;; Process complete lines
      (dolist (line lines)
        (let* ((raw (string-trim line))
               (parts (split-string raw "|||" t))
               (file (vulpea-db-sync--fswatch-normalize-path (car parts)))
               (flags (cadr parts)))
          (when (and file
                     (not (string-empty-p file))
                     (vulpea-db-sync--fswatch-path-valid-p file)
                     (not (string-match-p "/\\.git/" file))
                     (not (string-match-p "/\\.#" file))
                     (not (string-match-p "#$" file))
                     (not (string-match-p "~$" file)))
            ;; A valid watched-path event means the current path style
            ;; works; lock it in so a later stray error cannot flip it.
            (setq vulpea-db-sync--fswatch-seen-valid-event t)
            (cond
             ;; Dir-locals file event: creations, edits, removals and
             ;; renames are all diffed against the stored content hash
             ((vulpea-db-sync--dir-locals-file-p file)
              (vulpea-db-sync--handle-dir-locals-event file))
             ;; Explicit removal event
             ((and flags (string-match-p "Removed" flags))
              (vulpea-db-sync--handle-removed-file file))
             ;; File/directory no longer exists (e.g., moved to trash)
             ((not (file-exists-p file))
              (vulpea-db-sync--handle-removed-file file))
             ;; Directory created/renamed - scan for org files inside
             ;; (and dir-locals files, which fswatch may not report
             ;; individually for a directory moved into the tree)
             ((file-directory-p file)
              (dolist (dl-file (vulpea-db-sync--list-dir-locals-files file))
                (vulpea-db-sync--handle-dir-locals-event dl-file))
              (dolist (org-file (vulpea-db-sync--list-org-files file))
                (vulpea-db-sync--enqueue org-file)))
             ;; Regular file change
             ((vulpea-db-sync--org-file-p file)
              (vulpea-db-sync--enqueue-change file)))))))))

(defun vulpea-db-sync--fswatch-sentinel (proc event)
  "Handle fswatch PROC sentinel EVENT.

A dead fswatch is restarted after a delay, unless it keeps dying
right after it starts: every restart would end the same way, so
after `vulpea-db-sync--fswatch-max-failed-starts' such deaths in a
row it is given up on (see `vulpea-db-sync--fswatch-give-up')."
  (unless (process-live-p proc)
    (let* ((failed-start
            (or (null vulpea-db-sync--fswatch-started-at)
                (< (- (float-time) vulpea-db-sync--fswatch-started-at)
                   vulpea-db-sync--fswatch-min-uptime)))
           ;; What a long-lived process printed first is old news,
           ;; not the cause of its death
           (reason (concat (string-trim event)
                           (when (and failed-start
                                      vulpea-db-sync--fswatch-complaint)
                             (concat ": " vulpea-db-sync--fswatch-complaint)))))
      (setq vulpea-db-sync--fswatch-process nil)
      (setq vulpea-db-sync--fswatch-failed-starts
            (if failed-start (1+ vulpea-db-sync--fswatch-failed-starts) 0))
      (if (>= vulpea-db-sync--fswatch-failed-starts
              vulpea-db-sync--fswatch-max-failed-starts)
          (vulpea-db-sync--fswatch-give-up reason)
        (message "Vulpea: fswatch process died (%s), restarting..." reason)
        ;; Restart after a delay.  The timer is tracked so that
        ;; `vulpea-db-sync--stop-external-monitoring' can cancel a
        ;; restart scheduled between the process dying and monitoring
        ;; being stopped.
        (setq vulpea-db-sync--fswatch-restart-timer
              (run-at-time vulpea-db-sync--fswatch-restart-delay nil
                           #'vulpea-db-sync--setup-fswatch 'retry))))))

(defun vulpea-db-sync--fswatch-give-up (reason)
  "Give up on restarting fswatch after repeated failures due to REASON.

With the `auto' method external changes are then detected as they
are without fswatch: by polling, with filenotify watching the sync
directories.  The `fswatch' method asks for fswatch and nothing
else, so nothing takes over.  Either way fswatch is tried again the
next time external monitoring starts."
  ;; A fired timer left here would make the directory commands take
  ;; fswatch for the running backend
  (setq vulpea-db-sync--fswatch-restart-timer nil
        vulpea-db-sync--fswatch-failure reason)
  (let ((fallback (eq vulpea-db-sync-external-method 'auto)))
    (display-warning
     'vulpea
     (format (concat "fswatch keeps exiting right after it starts (%s). %s;"
                     " toggle `vulpea-db-autosync-mode' to try fswatch again.")
             reason
             (if fallback
                 "Using polling for external changes instead"
               "Changes made outside Emacs are not picked up"))
     :warning)
    (when fallback
      (vulpea-db-sync--setup-polling)
      (mapc #'vulpea-db-sync--watch-root vulpea-db-sync-directories))))

(defun vulpea-db-sync--setup-polling ()
  "Setup polling-based external monitoring.

No-op when a timer is already running, so repeated calls do not
leak orphaned polling timers."
  (when (and vulpea-db-sync-directories
             (not vulpea-db-sync--poll-timer)
             ;; Only setup polling if there are valid directories
             (vulpea-db-sync--reachable-roots))
    ;; The first poll records the baseline from its own listing:
    ;; statting the collection here would block activation (about
    ;; 1.5s at 100k files)
    (clrhash vulpea-db-sync--file-attributes)
    (setq vulpea-db-sync--poll-baseline (float-time)
          vulpea-db-sync--poll-not-before 0
          vulpea-db-sync--poll-cost nil)
    ;; Start polling timer
    (setq vulpea-db-sync--poll-timer
          (run-with-timer vulpea-db-sync-poll-interval
                          vulpea-db-sync-poll-interval
                          #'vulpea-db-sync--check-external-changes))
    (vulpea-db-sync--message "Vulpea: Started polling for external changes every %s seconds"
                             vulpea-db-sync-poll-interval)))

(defun vulpea-db-sync--update-file-attributes-cache (&optional dirs)
  "Update cache of file attributes for all org files.

With DIRS non-nil, only those directories are scanned; the polling
backend caches a just-added directory this way without rescanning
everything.  Defaults to `vulpea-db-sync-directories'."
  (dolist (dir (or dirs vulpea-db-sync-directories))
    (when (file-directory-p dir)
      (dolist (file (vulpea-db-sync--list-org-files dir))
        (when-let* ((attrs (file-attributes file)))
          (puthash file (file-attribute-modification-time attrs)
                   vulpea-db-sync--file-attributes))))))

(defun vulpea-db-sync--busy-p ()
  "Return non-nil while autosync has indexing work under way.
Files waiting in the queue, requests in the worker, or a directory
listing still running."
  (or vulpea-db-sync--queue
      (vulpea-db-worker-busy-p)
      (process-live-p (get-process "vulpea-scan"))))

(defun vulpea-db-sync--poll-effective-interval ()
  "Return how often polls actually run, in seconds.
`vulpea-db-sync-poll-interval', stretched when the last poll was
expensive (see `vulpea-db-sync--poll-max-share')."
  (max vulpea-db-sync-poll-interval
       (/ (or vulpea-db-sync--poll-cost 0)
          vulpea-db-sync--poll-max-share)))

(defun vulpea-db-sync--check-external-changes ()
  "Check for externally modified files by comparing mtimes.

Uses fd (or find) subprocess to list files asynchronously, then
compares modification times in the callback.  Skips the tick while
a previous poll is still listing, while a sync is in progress (the
first poll after it catches up), and until the last poll's cost
allows another (see `vulpea-db-sync--poll-max-share').

Detects three types of changes:
- New files: files not previously in the cache
- Modified files: files with changed modification time
- Deleted files: files in cache but no longer on disk"
  (unless (or vulpea-db-sync--poll-scan-in-progress
              (< (float-time) vulpea-db-sync--poll-not-before)
              (vulpea-db-sync--busy-p))
    (setq vulpea-db-sync--poll-scan-in-progress t)
    (let ((timer vulpea-db-sync--poll-timer))
      (vulpea-db-sync--scan-files-async
       vulpea-db-sync-directories
       (lambda (files)
         ;; Polling was stopped, and maybe started again, while the
         ;; listing ran: the result belongs to nobody
         (when (eq timer vulpea-db-sync--poll-timer)
           (let ((start (float-time)))
             (unwind-protect
                 (vulpea-db-sync--check-external-changes-with-files files)
               (setq vulpea-db-sync--poll-scan-in-progress nil
                     vulpea-db-sync--poll-cost (- (float-time) start)
                     vulpea-db-sync--poll-not-before
                     (+ start (/ vulpea-db-sync--poll-cost
                                 vulpea-db-sync--poll-max-share)))))))))))

(defun vulpea-db-sync--drop-unlisted (paths)
  "Return PATHS without those a listing had no chance to include.

PATHS are missing from the last listing.  Under a sync directory that
is unreachable that says nothing about them: the volume is gone, not
the files.  Under one that could not be read in full they are looked
up on disk."
  (when paths
    (let (away partial)
      (dolist (dir vulpea-db-sync-directories)
        (cond
         ((not (vulpea-db-sync--reachable-p dir))
          (push (vulpea-db-sync--normalize-directory dir) away))
         ((member (expand-file-name dir) vulpea-db-sync--incomplete-roots)
          (push (vulpea-db-sync--normalize-directory dir) partial))))
      (if (not (or away partial))
          paths
        (let ((under-p (lambda (path dirs)
                         (seq-some
                          (lambda (dir)
                            (vulpea-db-sync--under-directory-p path dir))
                          dirs))))
          (seq-remove (lambda (path)
                        (or (funcall under-p path away)
                            (and (funcall under-p path partial)
                                 (file-exists-p path))))
                      paths))))))

(defun vulpea-db-sync--check-external-changes-with-files (files)
  "Compare FILES against cached mtimes and enqueue modified ones.

FILES is a list of org file paths from async directory scan.  On
the first poll after polling started (see
`vulpea-db-sync--poll-baseline') the mtimes are only recorded, and
just the files modified since polling started are queued."
  (let ((seen (make-hash-table :test 'equal :size (length files)))
        ;; A margin for file systems with coarse mtimes (FAT has 2s)
        (since (and vulpea-db-sync--poll-baseline
                    (- vulpea-db-sync--poll-baseline 2)))
        ;; Matching every path against `file-name-handler-alist' is
        ;; about half the cost of a stat.  Under roots without a
        ;; handler (not remote, not quoted) the handlers that can
        ;; match a note (epa-file, jka-compr) leave `file-attributes'
        ;; alone anyway
        (handlers (and (seq-some
                        (lambda (dir)
                          (find-file-name-handler (expand-file-name dir)
                                                  'file-attributes))
                        vulpea-db-sync-directories)
                       file-name-handler-alist)))
    (setq vulpea-db-sync--poll-baseline nil)
    (dolist (file files)
      ;; One stat per file; a file gone since the listing has no
      ;; attributes and is handled as deleted below
      (when-let* ((attrs (let ((file-name-handler-alist handlers))
                           (file-attributes file))))
        (let ((mtime (file-attribute-modification-time attrs))
              (cached (gethash file vulpea-db-sync--file-attributes)))
          (puthash file mtime vulpea-db-sync--file-attributes)
          (puthash file t seen)
          (when (cond
                 (since (time-less-p since mtime))
                 ;; New file - not in cache before
                 ((not cached))
                 ;; Modified file - mtime changed
                 (t (not (equal mtime cached))))
            (vulpea-db-sync--enqueue-change file attrs)))))
    ;; Detect deletions - files in cache but not seen on disk
    (let (removed)
      (maphash (lambda (path _)
                 (unless (gethash path seen)
                   (push path removed)))
               vulpea-db-sync--file-attributes)
      (setq removed (vulpea-db-sync--drop-unlisted removed))
      (let ((tracked (when removed
                       (hash-table-keys vulpea-db-sync--file-attributes))))
        (dolist (path removed)
          (remhash path vulpea-db-sync--file-attributes)
          (vulpea-db-sync--handle-removed-file path))
        (vulpea-db-sync--announce-emptied-roots removed tracked)))
    ;; Diff dir-locals files alongside the org files (the polling
    ;; backend is the only external monitor here, so nothing else
    ;; would notice their changes)
    (vulpea-db-sync--check-dir-locals files)))

;;; Debug/Testing

(defun vulpea-db-sync--test-scan (dir)
  "Test function to measure directory scan performance.
Returns list of files found in DIR."
  (let* ((files nil)
         (start-time (current-time))
         (buffer "")
         (process (start-process
                   "vulpea-find-test"
                   nil
                   "find" dir
                   "-type" "f"
                   "-name" "*.org"
                   "-print")))
    (set-process-filter
     process
     (lambda (_proc output)
       (setq buffer (concat buffer output))
       (let ((last-newline (string-match-p "\n[^\n]*\\'" buffer)))
         (when last-newline
           (let ((complete-part (substring buffer 0 (1+ last-newline))))
             (dolist (file (split-string complete-part "\n" t))
               (push file files))
             (setq buffer (substring buffer (1+ last-newline))))))))

    (set-process-sentinel
     process
     (lambda (_proc _event)
       (when (not (string-empty-p buffer))
         (push buffer files))
       (let ((duration (float-time (time-subtract (current-time) start-time))))
         (message "Test scan: %d files found in %.2fs" (length files) duration))))

    ;; Return process for async handling
    process))

;;; Provide

(provide 'vulpea-db-sync)
;;; vulpea-db-sync.el ends here
