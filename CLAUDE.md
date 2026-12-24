# vulpea

A note management library for Org mode, with its own SQLite database. The database and the data model are
vulpea's own: org-roam commands and assumptions don't apply here.

[Architecture](docs/architecture.org) records the design decisions and why they were made. Read it before
changing how things work. [Sync architecture](docs/sync-architecture.org) covers file watching and the worker.

## Commands

The project uses [Eldev](https://emacs-eldev.github.io/eldev/).

```bash
make prepare                               # install dependencies
make lint
make test                                  # all tests
eldev test -f test/vulpea-db-query-test.el # one test file
```

The mentions tests need `rg` and skip themselves without it.

## Layout

- `vulpea.el`: the main entry point, `vulpea-note.el`: the note structure
- `vulpea-db.el`: schema, connection and writes
- `vulpea-db-query.el`: reads
- `vulpea-db-extract.el`: parses Org files into note data
- `vulpea-db-sync.el`: file watching and the update queue
- `vulpea-db-worker.el`: the background extraction worker
- `vulpea-buffer.el`: edits in Org buffers, `vulpea-meta.el`: the metadata API on top of it
- `vulpea-schema*.el`: note schemas, `vulpea-select.el`: completion, `vulpea-mentions.el`: unlinked mentions
- `test/`: ERT tests, with shared helpers in `vulpea-test-helpers.el` and sample notes in `note-files/`
- `bench/`: benchmarks. Run them compiled, interpreted numbers mean little.

## Conventions

- Write the test first, and use the temporary database helpers. Tests never touch a real database.
- A variable that users set is a `defcustom`.
- CI lints on Emacs 30.2, where checkdoc is stricter than on newer versions. The first line of a docstring
  must not have third-person verbs ("returns", "holds", "keeps"), and lines stay within 80 columns.
- User-visible changes go to `CHANGELOG.org` under Unreleased, and to the docs they affect.
- Commit messages are semantic: `feat:`, `fix:`, `docs:`, `refactor:`, `perf:`, `test:`, `chore:`.
