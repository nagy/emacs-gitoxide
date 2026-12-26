# AGENTS.md — emacs-gitoxide

## Purpose

`emacs-gitoxide` binds gitoxide for Emacs. The Rust cdylib dynamic module uses
`emacs-module-rs` and `gix`; the native `gitoxide-core` module exposes the raw
bindings and the `gitoxide` package adds lazy `cl-defstruct` types with
`map.el` and `seq.el` methods. Read-only inspection only. Emacs 31.1, Rust
1.95. License: AGPL-3.0-or-later.

## Layout

- `src/lib.rs` — dynamic module: repository, refs, commits, trees, entries,
  blobs, tags and lazy revwalks as opaque user pointers; installed as
  `gitoxide-core.so`.
- `gitoxide.el` — `cl-defstruct` records, collection sequences and `map.el` /
  `seq.el` methods.
- `gitoxide-magit.el` — optional global minor mode advising
  `magit-process-git` with a strict read-only whitelist and external fallback.
- `test/` — ERT suites for each source unit and the shared Git fixture helper.
  `gitoxide-magit-test.el` stubs Magit when it is unavailable.
- `flake.nix` — crane dynamic-module build, the house Emacs package build, dev
  shells and treefmt.

## Build and test

- `nix flake check` — the gate. Run before done.
- `cargo test` — fast Rust loop in the Rust dev shell.
- `emacs --batch -L . -L /path/to/module -L test -l test/gitoxide-test.el -f
  ert-run-tests-batch-and-exit` — one ERT suite; put a locally built
  `gitoxide-core.so` in a directory on `load-path`.
- `nix fmt` — treefmt over Nix, Rust and TOML. Never run a formatter standalone.

## Architecture

The module owns opaque Rust state; `gitoxide.el` owns Lisp records and
collection semantics. Every record or collection carries a user pointer to its
module handle and the `gitoxide-repository` it came from.

### Module

`src/lib.rs` stores `gix::Repository` clones with object ids or reference names
in user-pointer handles. `gitoxide-core-*` functions are the only FFI surface;
there is no write path to refs, the index, the worktree or the object database.
Handles cache decoded commit, tree, ref, tag and blob fields; tree entries are
decoded once per handle, and blob size uses the object header without reading
content. Git byte data crosses the FFI as unibyte strings. The revwalk uses a
shallow-aware `Find` wrapper around `gix::traverse::commit::Simple` and a cache
so `seq-elt` advances incrementally; `oldest-first` materializes and sorts once,
and `seq-copy` starts a fresh walk.

### Elisp

Record structs wrap handles and resolve public slots lazily through
`gitoxide--define-lazy-accessors`; `map-put!` changes only Lisp-side slots.
`gitoxide-tree` is both a map of entry names and a sequence of entries;
`gitoxide-refs` and `gitoxide-revwalk` are sequences. Collection sequences
delegate indexed access, length and copy to the module; bounded take/drop/subseq
on a revwalk only advance as far as needed, and subsetting methods return lists.
`gitoxide--define-map` and `gitoxide--define-seq` generate the generic methods.
Repository commit/tree/blob/log lookups peel to the requested kind; annotated
tag lookup rejects lightweight tags with `user-error`.

`gitoxide-magit.el` adds an optional global minor mode that advises
`magit-process-git` with `:around`.  It matches exact read-only argv shapes
with `pcase`, serves simple queries, `branch --merged`/`--contains`,
`describe --contains` and `--long --tags`, `name-rev`,
`for-each-ref` with default, `%(refname)` or `%(symref)%(refname:short)`
format, `--count=<n>` and `--sort=[-]version:refname`,
`config --list -z`, `config --get-all --include` in local, global and merged
scopes, `config --bool --include`, `merge-base
--is-ancestor`, `ls-files --error-unmatch`, `worktree list --porcelain -z`,
stash `reflog`, full `symbolic-ref`, `rev-parse --verify --abbrev-ref` and
`--symbolic-full-name`, and supported log formats through the module, and
falls back to external Git on unsupported shapes, untrusted non-zero status
or stderr, remote directories, mailmap-affected commands outside `log` or
module failures.  Supported log formats resolve `%aN`, `%aE`, `%cN` and
`%cE` through `gix` mailmap.  Unmatched command
shapes log an external-fallback message; the allow list in
`gitoxide-magit--match` marks known shapes that fall back silently, including
`diff`, `show`, `status` and `update-index --refresh`.  Module errors log
before fallback unless no repository is discoverable above
`default-directory`.  Module-detected failures for config, symbolic refs,
describe, name-rev, rev-parse, merge-base
and ls-files are trusted results served without fallback.  `config --list -z`,
`config --get-all` and `config --bool` emit resolved includes like Git.
Successful command
results and trusted failures are memoized during Magit refreshes by effective
arguments and a module repository state token computed once per refresh and
covering HEAD, refs, shallow commits, object database, config, mailmap, index,
linked-worktree metadata and stash reflog state.  Negative `describe
--contains` results from an external fallback are memoized the same way.  The
module also keeps a bounded immutable commit-object cache and reloads cached
repository handles once per refresh.

## Rules

- Keep the module read-only. A write path breaks the safety argument for
  repository snapshots.
- Keep `gitoxide-magit.el` to exact read-only whitelisted shapes with external
  fallback; never intercept commands that can mutate repository state.
- Keep module-detected negative results for `describe`, `name-rev`,
  `rev-parse`, `config`, `symbolic-ref`, `merge-base` and `ls-files`
  explicitly trusted and memoized with their status, stdout and stderr.
- Keep the native `gitoxide-core` module free of type policy: records and
  `map.el` / `seq.el` methods belong in `gitoxide.el`.
- Keep opaque handles behind user pointers; do not convert whole trees, blobs
  or revwalks to eager Lisp collections at the FFI boundary.
- Keep public record slots lazy; constructors store only handles and repository
  links, and `map-put!` overrides only the Lisp-side cache.
- Keep `map-put!` on record structs limited to Lisp slots and make it signal
  `user-error` on `gitoxide-tree`; `map-delete` signals `user-error` on record
  and tree maps; git state never changes through `map.el`.
- Keep Git byte fields as unibyte strings end to end; do not run lossy UTF-8
  conversion on paths, refs, tree names, signatures, messages or encodings.
- Keep revwalk `oldest-first` and `newest-first` + `:first-parent` eager and
  documented; lazy sorts use gix's breadth-first or newest-first modes. Keep
  the walk shallow-aware.
- Keep subsetting sequence methods returning lists, documented in the README;
  do not pretend a reversed or sorted tree is still a Git tree.
- Keep the native module installed as `gitoxide-core.so` on Emacs's load path;
  the module init provides the `gitoxide-core` feature.
- Keep the `;;;###autoload` cookies on the two repository entry points.
- Tests create their own temporary Git repositories with the `git` CLI; never
  touch the host repository.

## Conventions

- Prefix public Elisp names with `gitoxide-` or `gitoxide-core-` and internals
  with `gitoxide--`.
- Docstrings use an imperative summary; mention arguments in signature order.
- Rust uses `#[defun]` for plain values and `#[defun(user_ptr)]` for handles.
- Rust errors use `emacs::Error::msg` or propagate `gix` errors.
- Commit messages: imperative subject, 72 columns or less.

## Testing

- One `test/<unit>-test.el` per source unit. `test/gitoxide-test-helper.el`
  builds the fixture repository and is not matched by the test glob.
- A behavior change ships a test in the unit suite.
- The fixture has three linear commits on `main`, a `feature` branch, an
  annotated tag `v1` and a lightweight tag `light`; merge, shallow, unborn,
  bare, detached, worktree, stash, config-include and non-UTF-8-name cases are
  built inside their tests.
- Revwalk tests assert bounded access stays lazy through
  `gitoxide-core-revwalk-cached-length`.

## Dependencies

| Dependency | Required | Why |
|---|---|---|
| Emacs 31.1 | yes | `cl-defstruct`, `cl-defmethod`, `map.el`, `seq.el` and `when-let*` |
| Rust 1.95 | yes | `gix` 0.91 and `emacs` 0.23 require it |
| `emacs` 0.23 | yes | dynamic-module bindings; built with `emacs-28` for unibyte strings |
| `gix` 0.91 | yes | read-only repository, ref, object and revision APIs |
| `git` | test only | builds the temporary fixture repositories |
