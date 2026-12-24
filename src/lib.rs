//! Emacs dynamic module exposing read-only gitoxide repository inspection.
//!
//! The native dynamic module `gitoxide-core` exposes these functions as
//! `gitoxide-core-*`; it is loaded as `gitoxide-core.so` from Emacs's
//! `load-path`. Repositories, refs, commits, trees, tree entries, blobs, tags
//! and revwalks are opaque user pointers; the `gitoxide` package wraps them in
//! `cl-defstruct` types and resolves their fields lazily.
//!
//! All operations are read-only: the module never writes refs, the index,
//! the worktree or the object database. Git byte data crosses the FFI as
//! unibyte strings, preserving non-UTF-8 names and messages losslessly.

#![deny(unsafe_code)]

use std::{
    cell::RefCell,
    collections::{HashMap, HashSet, VecDeque},
    sync::{LazyLock, Mutex},
};

use emacs::{Env, IntoLisp, Result, Value, defun};
use gix::{
    ObjectId,
    bstr::ByteSlice,
    objs::{Find, WriteTo},
    traverse::commit::{
        Parents, Simple,
        simple::{CommitTimeOrder, Sorting},
    },
};

emacs::plugin_is_GPL_compatible!();

#[emacs::module(
    name = "gitoxide-core",
    defun_prefix = "gitoxide-core",
    mod_in_name = false
)]
#[allow(
    clippy::missing_const_for_fn,
    clippy::unnecessary_wraps,
    reason = "the module macro requires an `fn(&Env) -> Result<()>` initializer"
)]
fn init(_: &Env) -> Result<()> {
    Ok(())
}

struct ShallowFind {
    repo: gix::Repository,
    shallow: Option<gix::shallow::Commits>,
}

impl ShallowFind {
    fn new(repo: &gix::Repository) -> Result<Self> {
        Ok(Self {
            repo: repo.clone(),
            shallow: repo.shallow_commits()?,
        })
    }
}

impl Find for ShallowFind {
    fn try_find<'a>(
        &self,
        id: &gix::hash::oid,
        buffer: &'a mut Vec<u8>,
    ) -> gix::Result<Option<gix::objs::Data<'a>>> {
        if self
            .shallow
            .as_ref()
            .is_none_or(|commits| commits.binary_search(&id.to_owned()).is_err())
        {
            return Find::try_find(&self.repo, id, buffer);
        }
        let Some(data) = Find::try_find(&self.repo, id, buffer)? else {
            return Ok(None);
        };
        let (kind, object_hash) = (data.kind, data.object_hash);
        if kind.is_commit() {
            let mut commit = gix::objs::CommitRef::from_bytes(data.data, object_hash)?;
            commit.parents.clear();
            let mut shallow_data = Vec::new();
            commit
                .write_to(&mut shallow_data)
                .map_err(gix::Error::from_error)?;
            drop(commit);
            *buffer = shallow_data;
        }
        Ok(Some(gix::objs::Data {
            kind,
            object_hash,
            data: buffer,
        }))
    }
}

type Walk = Simple<ShallowFind, fn(&gix::hash::oid) -> bool>;

fn bstr_bytes(bytes: &gix::bstr::BStr) -> Vec<u8> {
    let bytes: &[u8] = bytes;
    bytes.to_vec()
}

fn path_bytes(path: &std::path::Path) -> Result<Vec<u8>> {
    Ok(bstr_bytes(gix::path::os_str_into_bstr(path.as_os_str())?))
}

fn parse_oid(oid: &str) -> Result<ObjectId> {
    gix::ObjectId::from_hex(oid.as_bytes())
        .map_err(|err| emacs::Error::msg(format!("invalid object id `{oid}`: {err}")))
}

fn index_of(index: i64) -> Result<usize> {
    usize::try_from(index)
        .map_err(|_| emacs::Error::msg(format!("index must be non-negative, got {index}")))
}

fn string_list<'e>(env: &'e Env, strings: &[String]) -> Result<Value<'e>> {
    let mut values = Vec::with_capacity(strings.len());
    for string in strings {
        values.push(string.as_str().into_lisp(env)?);
    }
    env.list(&values)
}

fn triple_value(env: &Env, result: (i64, Vec<u8>, Vec<u8>)) -> Result<Value<'_>> {
    let (status, stdout, stderr) = result;
    let values = vec![
        status.into_lisp(env)?,
        stdout.into_lisp(env)?,
        stderr.into_lisp(env)?,
    ];
    env.list(&values)
}

const fn entry_kind_name(kind: gix::objs::tree::EntryKind) -> &'static str {
    use gix::objs::tree::EntryKind;
    match kind {
        EntryKind::Tree => "tree",
        EntryKind::Blob => "blob",
        EntryKind::BlobExecutable => "executable",
        EntryKind::Link => "link",
        EntryKind::Commit => "commit",
    }
}

const fn state_name(state: gix::state::InProgress) -> &'static str {
    use gix::state::InProgress;
    match state {
        InProgress::ApplyMailbox => "apply-mailbox",
        InProgress::ApplyMailboxRebase => "apply-mailbox-rebase",
        InProgress::Bisect => "bisect",
        InProgress::CherryPick => "cherry-pick",
        InProgress::CherryPickSequence => "cherry-pick-sequence",
        InProgress::Merge => "merge",
        InProgress::Rebase => "rebase",
        InProgress::RebaseInteractive => "rebase-interactive",
        InProgress::Revert => "revert",
        InProgress::RevertSequence => "revert-sequence",
    }
}

fn validate_kind(
    repo: &gix::Repository,
    id: ObjectId,
    expected: gix::objs::Kind,
    label: &str,
) -> Result<()> {
    let header = repo.find_header(id)?;
    if header.kind() != expected {
        return Err(emacs::Error::msg(format!(
            "object {id} was supposed to be a {label}, but is a {}",
            header.kind()
        )));
    }
    Ok(())
}

fn path_from_bytes(path: Vec<u8>) -> Result<std::path::PathBuf> {
    Ok(gix::path::from_bstring(gix::bstr::BString::from(path))?)
}

// Repository

const COMMIT_CACHE_CAPACITY: usize = 4096;

#[derive(Clone)]
struct CachedCommit {
    id: ObjectId,
    data: Vec<u8>,
}

#[derive(Default)]
struct CommitCache {
    entries: HashMap<ObjectId, CachedCommit>,
    order: VecDeque<ObjectId>,
}

impl CommitCache {
    fn get(&mut self, id: ObjectId) -> Option<CachedCommit> {
        let cached = self.entries.get(&id)?.clone();
        if let Some(position) = self.order.iter().position(|entry| *entry == id) {
            self.order.remove(position);
        }
        self.order.push_back(id);
        Some(cached)
    }

    fn insert(&mut self, commit: CachedCommit) {
        let id = commit.id;
        if self.entries.len() >= COMMIT_CACHE_CAPACITY
            && !self.entries.contains_key(&id)
            && let Some(oldest) = self.order.pop_front()
        {
            self.entries.remove(&oldest);
        }
        if self.entries.insert(id, commit).is_none() {
            self.order.push_back(id);
        }
    }
}

static COMMIT_CACHE: LazyLock<Mutex<CommitCache>> =
    LazyLock::new(|| Mutex::new(CommitCache::default()));

fn commit_cache() -> std::sync::MutexGuard<'static, CommitCache> {
    COMMIT_CACHE
        .lock()
        .unwrap_or_else(std::sync::PoisonError::into_inner)
}

fn cached_commit_data(repo: &gix::Repository, id: ObjectId) -> Result<CachedCommit> {
    if let Some(cached) = commit_cache().get(id) {
        return Ok(cached);
    }
    let commit = repo.find_commit(id)?;
    let cached = CachedCommit {
        id,
        data: commit.data.clone(),
    };
    commit_cache().insert(cached.clone());
    Ok(cached)
}

struct RepositoryHandle {
    repo: gix::Repository,
}

/// Reload REPO so configuration and caches reflect disk state.
#[defun]
fn repository_reload(repo: &mut RepositoryHandle) -> Result<()> {
    repo.repo.reload()?;
    Ok(())
}

/// Open the repository at PATH.
#[defun(user_ptr)]
fn open(path: Vec<u8>) -> Result<RepositoryHandle> {
    Ok(RepositoryHandle {
        repo: gix::open(path_from_bytes(path)?)?,
    })
}

/// Discover the repository containing or above PATH.
#[defun(user_ptr)]
fn discover(path: Vec<u8>) -> Result<RepositoryHandle> {
    Ok(RepositoryHandle {
        repo: gix::discover(path_from_bytes(path)?)?,
    })
}

fn hash_u64(hash: &mut u64, value: u64) {
    for byte in value.to_le_bytes() {
        *hash ^= u64::from(byte);
        *hash = hash.wrapping_mul(0x1000_0000_01b3);
    }
}

fn hash_bytes(hash: &mut u64, bytes: &[u8]) {
    hash_u64(hash, bytes.len() as u64);
    for byte in bytes {
        *hash ^= u64::from(*byte);
        *hash = hash.wrapping_mul(0x1000_0000_01b3);
    }
}

fn hash_option_bytes(hash: &mut u64, value: Option<&[u8]>) {
    match value {
        Some(bytes) => {
            hash_u64(hash, 1);
            hash_bytes(hash, bytes);
        }
        None => hash_u64(hash, 0),
    }
}

fn hash_metadata(hash: &mut u64, path: &std::path::Path) {
    match std::fs::symlink_metadata(path) {
        Ok(metadata) => {
            hash_u64(hash, 1);
            hash_u64(hash, metadata.len());
            if let Ok(modified) = metadata.modified()
                && let Ok(duration) = modified.duration_since(std::time::UNIX_EPOCH)
            {
                hash_u64(hash, duration.as_secs());
                hash_u64(hash, u64::from(duration.subsec_nanos()));
            } else {
                hash_u64(hash, 0);
            }
        }
        Err(_) => hash_u64(hash, 0),
    }
}

fn hash_dir_listing(hash: &mut u64, path: &std::path::Path) {
    let mut entries = Vec::new();
    if let Ok(read_dir) = std::fs::read_dir(path) {
        for entry in read_dir.flatten() {
            let name = entry.file_name();
            let bytes = name.as_encoded_bytes().to_vec();
            let metadata = entry.metadata().ok().map(|metadata| {
                let modified = metadata
                    .modified()
                    .ok()
                    .and_then(|time| time.duration_since(std::time::UNIX_EPOCH).ok());
                (
                    metadata.len(),
                    modified
                        .map(|duration| (duration.as_secs(), u64::from(duration.subsec_nanos()))),
                )
            });
            entries.push((bytes, metadata));
        }
    }
    entries.sort_by(|left, right| left.0.cmp(&right.0));
    hash_u64(hash, entries.len() as u64);
    for (name, metadata) in entries {
        hash_bytes(hash, &name);
        if let Some((len, modified)) = metadata {
            hash_u64(hash, 1);
            hash_u64(hash, len);
            if let Some((seconds, nanos)) = modified {
                hash_u64(hash, seconds);
                hash_u64(hash, nanos);
            } else {
                hash_u64(hash, 0);
            }
        } else {
            hash_u64(hash, 0);
        }
    }
}

fn hash_file_contents(hash: &mut u64, path: &std::path::Path) {
    match std::fs::read(path) {
        Ok(bytes) => {
            hash_u64(hash, 1);
            hash_bytes(hash, &bytes);
        }
        Err(_) => hash_u64(hash, 0),
    }
}

fn hash_grafts(hash: &mut u64, repo: &gix::Repository) {
    let git_dir = repo.git_dir().join("info/grafts");
    let common_dir = repo.common_dir().join("info/grafts");
    hash_file_contents(hash, &git_dir);
    if common_dir != git_dir {
        hash_file_contents(hash, &common_dir);
    }
}

fn hash_pseudo_refs(hash: &mut u64, repo: &gix::Repository) {
    let mut paths = Vec::new();
    let mut bases = vec![repo.git_dir()];
    if repo.common_dir() != repo.git_dir() {
        bases.push(repo.common_dir());
    }
    for base in bases {
        let Ok(entries) = std::fs::read_dir(base) else {
            continue;
        };
        for entry in entries.flatten() {
            let name = entry.file_name();
            let bytes = name.as_encoded_bytes();
            if (bytes == b"HEAD" || bytes.ends_with(b"_HEAD"))
                && entry
                    .file_type()
                    .is_ok_and(|kind| kind.is_file() || kind.is_symlink())
            {
                paths.push((bytes.to_vec(), entry.path()));
            }
        }
    }
    paths.sort_by(|left, right| left.0.cmp(&right.0));
    hash_u64(hash, paths.len() as u64);
    for (name, path) in paths {
        hash_bytes(hash, &name);
        hash_file_contents(hash, &path);
    }
}

fn hash_odb_state(hash: &mut u64, repo: &gix::Repository) {
    let objects_dir = repo.common_dir().join("objects");
    hash_metadata(hash, &objects_dir);
    hash_dir_listing(hash, &objects_dir);
    hash_dir_listing(hash, &objects_dir.join("pack"));
    hash_dir_listing(hash, &objects_dir.join("info"));
}

/// Return a token representing mutable repository state relevant to cached reads.
#[defun]
fn repository_state_token(repo: &RepositoryHandle) -> Result<String> {
    use gix::refs::TargetRef;

    let mut hash = 0xcbf2_9ce4_8422_2325_u64;
    if let Ok(head) = repo.repo.head() {
        hash_u64(&mut hash, 1);
        hash_option_bytes(
            &mut hash,
            head.referent_name().map(|name| &**name.as_bstr()),
        );
        match head.id().map(gix::Id::detach) {
            Some(id) => {
                hash_u64(&mut hash, 1);
                hash_bytes(&mut hash, id.to_string().as_bytes());
            }
            None => hash_u64(&mut hash, 0),
        }
    } else {
        hash_u64(&mut hash, 0);
    }
    let mut refs = Vec::new();
    for reference in repo.repo.references()?.all()? {
        let reference = reference?;
        let name = reference.name().as_bstr().to_vec();
        let target = match reference.target() {
            TargetRef::Object(id) => {
                let mut value = b"o:".to_vec();
                value.extend_from_slice(id.to_string().as_bytes());
                value
            }
            TargetRef::Symbolic(name) => {
                let mut value = b"s:".to_vec();
                value.extend_from_slice(name.as_bstr());
                value
            }
        };
        refs.push((name, target));
    }
    refs.sort_by(|left, right| left.0.cmp(&right.0));
    hash_u64(&mut hash, refs.len() as u64);
    for (name, target) in refs {
        hash_bytes(&mut hash, &name);
        hash_bytes(&mut hash, &target);
    }
    hash_pseudo_refs(&mut hash, &repo.repo);
    hash_grafts(&mut hash, &repo.repo);
    if let Some(commits) = repo.repo.shallow_commits()? {
        hash_u64(&mut hash, commits.len() as u64);
        for id in commits.iter() {
            hash_bytes(&mut hash, id.to_string().as_bytes());
        }
    } else {
        hash_u64(&mut hash, 0);
    }
    let snapshot = repo.repo.config_snapshot();
    hash_bytes(&mut hash, &snapshot.plumbing().to_bstring());
    hash_odb_state(&mut hash, &repo.repo);
    if let Some(workdir) = repo.repo.workdir() {
        match std::fs::read(workdir.join(".mailmap")) {
            Ok(bytes) => {
                hash_u64(&mut hash, 1);
                hash_bytes(&mut hash, &bytes);
            }
            Err(_) => hash_u64(&mut hash, 0),
        }
    }
    if let Ok(Some(path)) = mailmap_file_path(&repo.repo) {
        hash_file_contents(&mut hash, &path);
    }
    hash_file_contents(&mut hash, &repo.repo.index_path());
    if let Ok(worktrees) = repo.repo.worktrees() {
        hash_u64(&mut hash, worktrees.len() as u64);
        for worktree in worktrees {
            let git_dir = worktree.git_dir();
            hash_bytes(&mut hash, git_dir.as_os_str().as_encoded_bytes());
            for file in ["gitdir", "HEAD", "locked"] {
                hash_file_contents(&mut hash, &git_dir.join(file));
            }
        }
    } else {
        hash_u64(&mut hash, 0);
    }
    let common_dir = repo.repo.common_dir();
    hash_file_contents(&mut hash, &common_dir.join("logs/refs/stash"));
    if repo.repo.git_dir() != common_dir {
        hash_file_contents(&mut hash, &repo.repo.git_dir().join("logs/refs/stash"));
    }
    Ok(format!("{hash:016x}"))
}

/// Return REPO's Git directory as a unibyte string.
#[defun]
fn repository_git_dir(repo: &RepositoryHandle) -> Result<Vec<u8>> {
    path_bytes(repo.repo.git_dir())
}

/// Return REPO's worktree directory as a unibyte string, or nil when bare.
#[defun]
fn repository_workdir(repo: &RepositoryHandle) -> Result<Option<Vec<u8>>> {
    repo.repo.workdir().map(path_bytes).transpose()
}

/// Return non-nil when REPO is bare.
#[defun]
fn repository_bare_p(repo: &RepositoryHandle) -> Result<bool> {
    Ok(repo.repo.is_bare())
}

/// Return non-nil when REPO is shallow.
#[defun]
fn repository_shallow_p(repo: &RepositoryHandle) -> Result<bool> {
    Ok(repo.repo.is_shallow()?)
}

/// Return the operation in progress in REPO as a string, or nil.
#[defun]
fn repository_state(repo: &RepositoryHandle) -> Result<Option<&'static str>> {
    Ok(repo.repo.state().map(state_name))
}

fn normalize_path(path: &std::path::Path) -> std::path::PathBuf {
    use std::path::Component;

    let mut out = std::path::PathBuf::new();
    for component in path.components() {
        match component {
            Component::CurDir => {}
            Component::ParentDir => {
                out.pop();
            }
            Component::Prefix(prefix) => out.push(prefix.as_os_str()),
            Component::RootDir => out.push(std::path::MAIN_SEPARATOR_STR),
            Component::Normal(part) => out.push(part),
        }
    }
    out
}

fn quote_path_bytes(path: &[u8], quote_high_bytes: bool) -> Vec<u8> {
    let needs_quote = path.iter().any(|byte| {
        *byte < 0x20
            || *byte == 0x7f
            || *byte == b'"'
            || *byte == b'\\'
            || (quote_high_bytes && *byte >= 0x80)
    });
    if !needs_quote {
        return path.to_vec();
    }
    let mut out = Vec::with_capacity(path.len() + 2);
    out.push(b'"');
    for byte in path {
        match *byte {
            b'\x07' => out.extend_from_slice(b"\\a"),
            b'\x08' => out.extend_from_slice(b"\\b"),
            b'\t' => out.extend_from_slice(b"\\t"),
            b'\n' => out.extend_from_slice(b"\\n"),
            b'\x0b' => out.extend_from_slice(b"\\v"),
            b'\x0c' => out.extend_from_slice(b"\\f"),
            b'\r' => out.extend_from_slice(b"\\r"),
            b'"' => out.extend_from_slice(b"\\\""),
            b'\\' => out.extend_from_slice(b"\\\\"),
            byte if byte < 0x20 || byte == 0x7f || (quote_high_bytes && byte >= 0x80) => {
                out.push(b'\\');
                out.push(b'0' + ((byte >> 6) & 7));
                out.push(b'0' + ((byte >> 3) & 7));
                out.push(b'0' + (byte & 7));
            }
            byte => out.push(byte),
        }
    }
    out.push(b'"');
    out
}

fn split_path_components(bytes: &[u8]) -> Vec<&[u8]> {
    bytes
        .split(|byte| *byte == b'/')
        .filter(|part| !part.is_empty())
        .collect()
}

fn relative_path_bytes(from_dir: &[u8], target: &[u8]) -> Vec<u8> {
    let from = split_path_components(from_dir);
    let to = split_path_components(target);
    let mut common = 0;
    while common < from.len() && common < to.len() && from[common] == to[common] {
        common += 1;
    }
    let mut out = Vec::new();
    for _ in common..from.len() {
        out.extend_from_slice(b"../");
    }
    for (index, part) in to[common..].iter().enumerate() {
        if index > 0 {
            out.push(b'/');
        }
        out.extend_from_slice(part);
    }
    if out.is_empty() {
        out.push(b'.');
    }
    out
}

/// Return `ls-files --error-unmatch -- PATH` result for REPO from CWD.
///
/// Return `(-1 "" "")` when the shape needs Git's full pathspec semantics.
#[defun]
fn ls_files_error_unmatch<'e>(
    env: &'e Env,
    repo: &RepositoryHandle,
    path: Vec<u8>,
    cwd: Vec<u8>,
) -> Result<Value<'e>> {
    let fallback = (-1, Vec::new(), Vec::new());
    let Some(workdir) = repo.repo.workdir() else {
        return triple_value(env, fallback);
    };
    let Ok(cwd_path) = path_from_bytes(cwd) else {
        return triple_value(env, fallback);
    };
    let Ok(arg_path) = path_from_bytes(path.clone()) else {
        return triple_value(env, fallback);
    };
    let workdir = normalize_path(workdir);
    let cwd = normalize_path(&cwd_path);
    let Ok(cwd_rel) = cwd.strip_prefix(&workdir) else {
        return triple_value(env, fallback);
    };
    let trailing_slash = path.len() > 1 && path.ends_with(b"/");
    let joined = if arg_path.is_absolute() {
        arg_path
    } else {
        cwd.join(arg_path)
    };
    let arg = normalize_path(&joined);
    let Ok(rel) = arg.strip_prefix(&workdir) else {
        return triple_value(env, fallback);
    };
    if rel.as_os_str().is_empty() {
        return triple_value(env, fallback);
    }
    let Ok(rel_bytes) = path_bytes(rel) else {
        return triple_value(env, fallback);
    };
    let Ok(cwd_rel_bytes) = path_bytes(cwd_rel) else {
        return triple_value(env, fallback);
    };
    let Ok(index) = repo.repo.open_index() else {
        return triple_value(env, fallback);
    };
    if index.is_sparse() {
        return triple_value(env, fallback);
    }
    let target = gix::bstr::BStr::new(&rel_bytes);
    let mut found = false;
    let mut conflict = false;
    let mut has_children = false;
    for entry in index.entries() {
        let entry_path = entry.path(&index);
        let entry_bytes: &[u8] = entry_path.as_ref();
        if entry_path == target {
            if entry.stage() == gix::index::entry::Stage::Unconflicted {
                found = true;
            } else {
                conflict = true;
            }
        } else if entry_bytes.len() > rel_bytes.len()
            && entry_bytes.starts_with(&rel_bytes)
            && entry_bytes[rel_bytes.len()] == b'/'
        {
            has_children = true;
        }
    }
    if conflict || has_children {
        return triple_value(env, fallback);
    }
    if found && !trailing_slash {
        let quote_high_bytes = repo
            .repo
            .config_snapshot()
            .boolean("core.quotepath")
            .unwrap_or(true);
        let mut output = quote_path_bytes(
            &relative_path_bytes(&cwd_rel_bytes, &rel_bytes),
            quote_high_bytes,
        );
        output.push(b'\n');
        triple_value(env, (0, output, Vec::new()))
    } else {
        let mut stderr = b"error: pathspec '".to_vec();
        stderr.extend_from_slice(&path);
        stderr.extend_from_slice(
            b"' did not match any file(s) known to git\nDid you forget to 'git add'?\n",
        );
        triple_value(env, (1, Vec::new(), stderr))
    }
}

struct WorktreeListEntry {
    path: Vec<u8>,
    bare: bool,
    head: Vec<u8>,
    branch: Option<Vec<u8>>,
    locked: Option<Vec<u8>>,
}

fn worktree_list_entry(
    repo: &gix::Repository,
    path: Vec<u8>,
    locked: Option<Vec<u8>>,
) -> Result<Option<WorktreeListEntry>> {
    if repo.is_bare() {
        return Ok(Some(WorktreeListEntry {
            path,
            bare: true,
            head: Vec::new(),
            branch: None,
            locked,
        }));
    }
    let Ok(head) = repo.head() else {
        return Ok(None);
    };
    let branch = head.referent_name().map(|name| bstr_bytes(name.as_bstr()));
    let head_id = head
        .id()
        .map_or_else(|| gix::ObjectId::null(repo.object_hash()), gix::Id::detach);
    Ok(Some(WorktreeListEntry {
        path,
        bare: false,
        head: head_id.to_string().into_bytes(),
        branch,
        locked,
    }))
}

/// Return `worktree list --porcelain -z` output for REPO, or nil to fall back.
#[defun]
fn worktree_list_porcelain(repo: &RepositoryHandle) -> Result<Option<Vec<u8>>> {
    let Ok(main) = repo.repo.main_repo() else {
        return Ok(None);
    };
    let main_bare = main.is_bare();
    let main_path = if main_bare {
        match path_bytes(main.git_dir()) {
            Ok(path) => path,
            Err(_) => return Ok(None),
        }
    } else {
        match main.workdir().map(path_bytes) {
            Some(Ok(path)) => path,
            _ => return Ok(None),
        }
    };
    let Some(main_entry) = worktree_list_entry(&main, main_path, None)? else {
        return Ok(None);
    };
    let Ok(proxies) = repo.repo.worktrees() else {
        return Ok(None);
    };
    let mut linked = Vec::new();
    for proxy in proxies {
        if proxy.is_prunable() {
            return Ok(None);
        }
        let Ok(base) = proxy.base() else {
            return Ok(None);
        };
        let locked = if proxy.is_locked() {
            let reason = proxy.lock_reason().map_or_else(Vec::new, Vec::from);
            Some(reason)
        } else {
            None
        };
        let Ok(repository) = proxy.into_repo() else {
            return Ok(None);
        };
        let Ok(path) = path_bytes(&base) else {
            return Ok(None);
        };
        let Some(entry) = worktree_list_entry(&repository, path, locked)? else {
            return Ok(None);
        };
        linked.push(entry);
    }
    linked.sort_by(|left, right| left.path.cmp(&right.path));
    let mut entries = Vec::with_capacity(linked.len() + 1);
    entries.push(main_entry);
    entries.extend(linked);
    let mut out = Vec::new();
    for entry in entries {
        out.extend_from_slice(b"worktree ");
        out.extend_from_slice(&entry.path);
        out.push(0);
        if entry.bare {
            out.extend_from_slice(b"bare");
            out.push(0);
        } else {
            out.extend_from_slice(b"HEAD ");
            out.extend_from_slice(&entry.head);
            out.push(0);
            if let Some(branch) = &entry.branch {
                out.extend_from_slice(b"branch ");
                out.extend_from_slice(branch);
                out.push(0);
            } else {
                out.extend_from_slice(b"detached");
                out.push(0);
            }
        }
        if let Some(reason) = entry.locked {
            out.extend_from_slice(b"locked");
            if !reason.is_empty() {
                out.push(b' ');
                out.extend_from_slice(&reason);
            }
            out.push(0);
        }
        out.push(0);
    }
    Ok(Some(out))
}

/// Return the full reference name HEAD points to as bytes, or nil when detached.
#[defun]
fn head_name(repo: &RepositoryHandle) -> Result<Option<Vec<u8>>> {
    let head = repo.repo.head()?;
    Ok(head.referent_name().map(|name| bstr_bytes(name.as_bstr())))
}

/// Return the object id HEAD points to, or nil when unborn.
#[defun]
fn head_id(repo: &RepositoryHandle) -> Result<Option<String>> {
    let mut head = repo.repo.head()?;
    Ok(head.try_peel_to_id()?.map(|id| id.detach().to_string()))
}

/// Return non-nil when HEAD is detached.
#[defun]
fn head_detached_p(repo: &RepositoryHandle) -> Result<bool> {
    Ok(repo.repo.head()?.is_detached())
}

/// Return non-nil when HEAD is unborn.
#[defun]
fn head_unborn_p(repo: &RepositoryHandle) -> Result<bool> {
    Ok(repo.repo.head()?.is_unborn())
}

/// Resolve revision specification SPEC to a single object id.
#[defun]
fn rev_parse(repo: &RepositoryHandle, spec: Vec<u8>) -> Result<String> {
    let spec = gix::bstr::BString::from(spec);
    let id = repo.repo.rev_parse_single(gix::bstr::BStr::new(&spec))?;
    Ok(id.detach().to_string())
}

/// Resolve revision specification SPEC, returning nil when it cannot be resolved.
#[defun]
fn try_rev_parse(repo: &RepositoryHandle, spec: Vec<u8>) -> Result<Option<String>> {
    let spec = gix::bstr::BString::from(spec);
    match repo.repo.rev_parse_single(gix::bstr::BStr::new(&spec)) {
        Ok(id) => Ok(Some(id.detach().to_string())),
        Err(err) if err.is_validation() || err.is_not_found() => Ok(None),
        Err(err) => Err(err.into()),
    }
}

/// Resolve revision specification SPEC and return its abbreviated object id.
#[defun]
fn short_id(repo: &RepositoryHandle, spec: Vec<u8>) -> Result<String> {
    let spec = gix::bstr::BString::from(spec);
    let id = repo.repo.rev_parse_single(gix::bstr::BStr::new(&spec))?;
    Ok(id.shorten()?.to_string())
}

fn is_symbolic_ref_spec(repo: &gix::Repository, spec: &[u8]) -> bool {
    if spec == b"HEAD" {
        return repo.head().is_ok_and(|head| head.referent_name().is_some());
    }
    let Ok(full) = gix::refs::FullName::try_from(gix::bstr::BString::from(spec.to_vec())) else {
        return false;
    };
    repo.find_reference(&full)
        .is_ok_and(|reference| matches!(reference.target(), gix::refs::TargetRef::Symbolic(_)))
}

fn resolve_ref_chain_for_rev_parse(
    repo: &gix::Repository,
    initial: &[u8],
) -> Result<Option<Vec<u8>>> {
    let mut current = initial.to_vec();
    for _ in 0..10 {
        if current == b"HEAD" {
            let Ok(head) = repo.head() else {
                return Ok(None);
            };
            match head.referent_name() {
                Some(referent) => {
                    current = bstr_bytes(referent.as_bstr());
                }
                None => return Ok(Some(current)),
            }
            continue;
        }
        let Ok(full) = gix::refs::FullName::try_from(gix::bstr::BString::from(current.clone()))
        else {
            return Ok(None);
        };
        match repo.find_reference(&full) {
            Ok(reference) => match reference.target() {
                gix::refs::TargetRef::Symbolic(target) => {
                    current = bstr_bytes(target.as_bstr());
                }
                gix::refs::TargetRef::Object(_) => return Ok(Some(current)),
            },
            Err(err) if err.is_not_found() => return Ok(None),
            Err(err) => return Err(err.into()),
        }
    }
    Ok(None)
}

/// Return `(STATUS STDOUT STDERR)` for `rev-parse --verify` of a reference.
///
/// ABBREV selects `--abbrev-ref` instead of `--symbolic-full-name`.
#[defun]
fn rev_parse_verify_ref<'e>(
    env: &'e Env,
    repo: &RepositoryHandle,
    spec: Vec<u8>,
    abbrev: Value<'_>,
) -> Result<Value<'e>> {
    let fallback = (-1, Vec::new(), Vec::new());
    if !simple_rev_ref_spec(&spec) {
        return triple_value(env, fallback);
    }
    let upstream = spec.ends_with(b"@{upstream}");
    let needs_refs = revision_needs_ref_check(&spec) || abbrev.is_not_nil();
    let refs = if needs_refs {
        let refs = collect_ref_names(&repo.repo)?;
        if revision_needs_ref_check(&spec)
            && revision_resolves_ambiguously(&repo.repo, &spec, &refs)
        {
            return triple_value(env, fallback);
        }
        Some(refs)
    } else {
        None
    };
    let spec_bstring = gix::bstr::BString::from(spec);
    let parsed = match repo.repo.rev_parse(gix::bstr::BStr::new(&spec_bstring)) {
        Ok(parsed) => parsed,
        Err(_) if upstream || is_symbolic_ref_spec(&repo.repo, &spec_bstring) => {
            return triple_value(env, fallback);
        }
        Err(_) => {
            return triple_value(
                env,
                (
                    128,
                    Vec::new(),
                    b"fatal: Needed a single revision\n".to_vec(),
                ),
            );
        }
    };
    let Some(reference) = parsed.first_reference() else {
        if upstream {
            return triple_value(env, fallback);
        }
        return triple_value(env, (0, Vec::new(), Vec::new()));
    };
    let initial = reference.name().as_bstr();
    let Some(full_name) = resolve_ref_chain_for_rev_parse(&repo.repo, initial)? else {
        return triple_value(env, fallback);
    };
    let mut output = if abbrev.is_not_nil() {
        let refs = refs.as_ref().expect("reference names were collected");
        shorten_unambiguous_ref_name(&repo.repo, &full_name, refs)
    } else {
        full_name
    };
    output.push(b'\n');
    triple_value(env, (0, output, Vec::new()))
}

/// Return the kind of object OID in REPO, or nil when it is absent.
#[defun]
fn object_kind(repo: &RepositoryHandle, oid: String) -> Result<Option<String>> {
    let id = parse_oid(&oid)?;
    let Some(header) = repo.repo.try_find_header(id)? else {
        return Ok(None);
    };
    Ok(Some(header.kind().to_string()))
}

fn peel_kind(repo: &RepositoryHandle, oid: &str, kind: gix::objs::Kind) -> Result<String> {
    let id = parse_oid(oid)?;
    let object = repo.repo.find_object(id)?.peel_to_kind(kind)?;
    Ok(object.id.to_string())
}

/// Peel OID in REPO to a commit and return its id.
#[defun]
fn peel_commit(repo: &RepositoryHandle, oid: String) -> Result<String> {
    peel_kind(repo, &oid, gix::objs::Kind::Commit)
}

/// Peel OID in REPO to a tree and return its id.
#[defun]
fn peel_tree(repo: &RepositoryHandle, oid: String) -> Result<String> {
    peel_kind(repo, &oid, gix::objs::Kind::Tree)
}

/// Peel OID in REPO to a blob and return its id.
#[defun]
fn peel_blob(repo: &RepositoryHandle, oid: String) -> Result<String> {
    peel_kind(repo, &oid, gix::objs::Kind::Blob)
}

/// Return the commit id OID in REPO.
#[defun(user_ptr)]
fn find_commit(repo: &RepositoryHandle, oid: String) -> Result<CommitHandle> {
    let id = parse_oid(&oid)?;
    validate_kind(&repo.repo, id, gix::objs::Kind::Commit, "commit")?;
    Ok(CommitHandle::new(&repo.repo, id))
}

/// Return the tree id OID in REPO.
#[defun(user_ptr)]
fn find_tree(repo: &RepositoryHandle, oid: String) -> Result<TreeHandle> {
    let id = parse_oid(&oid)?;
    validate_kind(&repo.repo, id, gix::objs::Kind::Tree, "tree")?;
    Ok(TreeHandle::new(&repo.repo, id))
}

/// Return the blob id OID in REPO.
#[defun(user_ptr)]
fn find_blob(repo: &RepositoryHandle, oid: String) -> Result<BlobHandle> {
    let id = parse_oid(&oid)?;
    validate_kind(&repo.repo, id, gix::objs::Kind::Blob, "blob")?;
    Ok(BlobHandle::new(&repo.repo, id))
}

/// Return the tag id OID in REPO.
#[defun(user_ptr)]
fn find_tag(repo: &RepositoryHandle, oid: String) -> Result<TagHandle> {
    let id = parse_oid(&oid)?;
    validate_kind(&repo.repo, id, gix::objs::Kind::Tag, "tag")?;
    Ok(TagHandle::new(&repo.repo, id))
}

// References

struct RefsHandle {
    repo: gix::Repository,
    names: Vec<gix::refs::FullName>,
}

#[derive(Clone)]
struct RefFields {
    id: Option<ObjectId>,
    symbolic_target: Option<gix::refs::FullName>,
}

struct ReferenceHandle {
    repo: gix::Repository,
    name: gix::refs::FullName,
    cache: RefCell<Option<RefFields>>,
}

impl ReferenceHandle {
    fn fields(&self) -> Result<RefFields> {
        let cached = self.cache.borrow().clone();
        if let Some(fields) = cached {
            return Ok(fields);
        }
        let found = self.repo.find_reference(&self.name)?;
        let fields = RefFields {
            id: found.try_id().map(gix::Id::detach),
            symbolic_target: match found.target() {
                gix::refs::TargetRef::Symbolic(name) => Some(name.to_owned()),
                gix::refs::TargetRef::Object(_) => None,
            },
        };
        *self.cache.borrow_mut() = Some(fields.clone());
        Ok(fields)
    }
}

/// Collect references in REPO, optionally limited to names starting with PREFIX.
#[defun(user_ptr)]
fn refs(repo: &RepositoryHandle, prefix: Option<Vec<u8>>) -> Result<RefsHandle> {
    let prefix = prefix.unwrap_or_default();
    let platform = repo.repo.references()?;
    let mut names = Vec::new();
    for reference in platform.all()? {
        let name = reference?.name().to_owned();
        let name_bytes: &[u8] = name.as_bstr();
        if prefix.is_empty() || name_bytes.starts_with(&prefix) {
            names.push(name);
        }
    }
    Ok(RefsHandle {
        repo: repo.repo.clone(),
        names,
    })
}

/// Return the number of references in REFS.
#[defun]
fn refs_length(refs: &RefsHandle) -> Result<i64> {
    i64::try_from(refs.names.len())
        .map_err(|_| emacs::Error::msg("reference count does not fit an Emacs integer"))
}

/// Return the reference at INDEX in REFS.
#[defun(user_ptr)]
fn refs_elt(refs: &RefsHandle, index: i64) -> Result<ReferenceHandle> {
    let index = index_of(index)?;
    let name = refs
        .names
        .get(index)
        .ok_or_else(|| emacs::Error::msg(format!("reference index {index} out of range")))?
        .clone();
    Ok(ReferenceHandle {
        repo: refs.repo.clone(),
        name,
        cache: RefCell::new(None),
    })
}

/// Return the full name bytes of REF.
#[defun]
fn ref_name(reference: &ReferenceHandle) -> Result<Vec<u8>> {
    Ok(bstr_bytes(reference.name.as_bstr()))
}

/// Return the object id REF points to, or nil when it is symbolic.
#[defun]
fn ref_id(reference: &ReferenceHandle) -> Result<Option<String>> {
    Ok(reference.fields()?.id.map(|id| id.to_string()))
}

/// Return the symbolic target bytes of REF, or nil when it points to an object.
#[defun]
fn ref_symbolic_target(reference: &ReferenceHandle) -> Result<Option<Vec<u8>>> {
    Ok(reference
        .fields()?
        .symbolic_target
        .map(|name| bstr_bytes(name.as_bstr())))
}

/// Return `(STATUS STDOUT STDERR)` for `symbolic-ref NAME` in REPO.
#[defun]
fn symbolic_ref<'e>(env: &'e Env, repo: &RepositoryHandle, name: Vec<u8>) -> Result<Value<'e>> {
    let fallback = (-1, Vec::new(), Vec::new());
    let error = || {
        let mut stderr = b"fatal: ref ".to_vec();
        stderr.extend_from_slice(&name);
        stderr.extend_from_slice(b" is not a symbolic ref\n");
        (128, Vec::new(), stderr)
    };
    let start_target = if name == b"HEAD" {
        match repo.repo.head() {
            Ok(head) => head.referent_name().map(|name| bstr_bytes(name.as_bstr())),
            Err(_) => return triple_value(env, fallback),
        }
    } else {
        let Ok(full) = gix::refs::FullName::try_from(gix::bstr::BString::from(name.clone())) else {
            return triple_value(env, fallback);
        };
        match repo.repo.find_reference(&full) {
            Ok(reference) => match reference.target() {
                gix::refs::TargetRef::Symbolic(target) => Some(bstr_bytes(target.as_bstr())),
                gix::refs::TargetRef::Object(_) => None,
            },
            Err(err) if err.is_not_found() => None,
            Err(_) => return triple_value(env, fallback),
        }
    };
    let Some(mut target) = start_target else {
        return triple_value(env, error());
    };
    let mut steps = 0;
    loop {
        if steps == 10 {
            return triple_value(env, fallback);
        }
        steps += 1;
        if target == b"HEAD" {
            match repo.repo.head() {
                Ok(head) => match head.referent_name() {
                    Some(referent) => {
                        target = bstr_bytes(referent.as_bstr());
                        continue;
                    }
                    None => break,
                },
                Err(_) => return triple_value(env, fallback),
            }
        }
        let Ok(full) = gix::refs::FullName::try_from(gix::bstr::BString::from(target.clone()))
        else {
            return triple_value(env, fallback);
        };
        match repo.repo.find_reference(&full) {
            Ok(reference) => match reference.target() {
                gix::refs::TargetRef::Symbolic(next) => {
                    target = bstr_bytes(next.as_bstr());
                }
                gix::refs::TargetRef::Object(_) => break,
            },
            Err(err) if err.is_not_found() => break,
            Err(_) => return triple_value(env, fallback),
        }
    }
    target.push(b'\n');
    triple_value(env, (0, target, Vec::new()))
}

/// Return `reflog --format=%gd%x00%aN%x00%at%x00%gs refs/stash` output, or nil.
#[defun]
fn reflog_stash(repo: &RepositoryHandle) -> Result<Option<Vec<u8>>> {
    if graft_file_exists(&repo.repo) || has_replace_refs(&repo.repo)? || has_mailmap(&repo.repo) {
        return Ok(None);
    }
    let Ok(name) = gix::refs::FullName::try_from(gix::bstr::BString::from("refs/stash")) else {
        return Ok(None);
    };
    let Ok(reference) = repo.repo.find_reference(&name) else {
        return Ok(None);
    };
    let mut platform = reference.log_iter();
    let Ok(Some(log)) = platform.rev() else {
        return Ok(None);
    };
    let mut lines = Vec::new();
    for line in log {
        let Ok(line) = line else {
            return Ok(None);
        };
        lines.push((line.new_oid, Vec::from(line.message)));
    }
    let mut out = Vec::new();
    for (index, (oid, message)) in lines.into_iter().enumerate() {
        if oid.is_null() {
            return Ok(None);
        }
        let Ok(commit) = repo.repo.find_commit(oid) else {
            return Ok(None);
        };
        let Ok(author) = commit.author() else {
            return Ok(None);
        };
        let Ok(time) = author.time() else {
            return Ok(None);
        };
        out.extend_from_slice(format!("stash@{{{index}}}").as_bytes());
        out.push(0);
        out.extend_from_slice(&bstr_bytes(author.name));
        out.push(0);
        out.extend_from_slice(time.seconds.to_string().as_bytes());
        out.push(0);
        out.extend_from_slice(&message);
        out.push(b'\n');
    }
    Ok(Some(out))
}

// Objects

#[derive(Clone)]
struct SignatureHandle {
    name: Vec<u8>,
    email: Vec<u8>,
    time: i64,
    offset: i64,
}

#[derive(Clone)]
struct CommitFields {
    tree_id: String,
    parent_ids: Vec<String>,
    author: SignatureHandle,
    committer: SignatureHandle,
    message: Vec<u8>,
    encoding: Option<Vec<u8>>,
}

struct CommitHandle {
    repo: gix::Repository,
    id: ObjectId,
    cache: RefCell<Option<CommitFields>>,
}

impl CommitHandle {
    fn new(repo: &gix::Repository, id: ObjectId) -> Self {
        Self {
            repo: repo.clone(),
            id,
            cache: RefCell::new(None),
        }
    }

    fn open(&self) -> Result<gix::Commit<'_>> {
        Ok(self.repo.find_commit(self.id)?)
    }

    fn fields(&self) -> Result<CommitFields> {
        let cached = self.cache.borrow().clone();
        if let Some(fields) = cached {
            return Ok(fields);
        }
        let commit = self.open()?;
        let tree_id = commit.tree_id()?.detach().to_string();
        let parent_ids = commit
            .parent_ids()
            .map(|id| id.detach().to_string())
            .collect();
        let author_sig = commit.author()?;
        let author = SignatureHandle::from_ref(&author_sig)?;
        let committer_sig = commit.committer()?;
        let committer = SignatureHandle::from_ref(&committer_sig)?;
        let message = bstr_bytes(commit.message_raw()?);
        let decoded = commit.decode()?;
        let encoding = decoded.encoding.map(bstr_bytes);
        let fields = CommitFields {
            tree_id,
            parent_ids,
            author,
            committer,
            message,
            encoding,
        };
        *self.cache.borrow_mut() = Some(fields.clone());
        Ok(fields)
    }
}

#[derive(Clone)]
struct OwnedTreeEntry {
    name: Vec<u8>,
    mode: u16,
    kind: &'static str,
    id: ObjectId,
}

struct TreeHandle {
    repo: gix::Repository,
    id: ObjectId,
    cache: RefCell<Option<Vec<OwnedTreeEntry>>>,
}

impl TreeHandle {
    fn new(repo: &gix::Repository, id: ObjectId) -> Self {
        Self {
            repo: repo.clone(),
            id,
            cache: RefCell::new(None),
        }
    }

    fn ensure_entries(&self) -> Result<()> {
        if self.cache.borrow().is_some() {
            return Ok(());
        }
        let tree = self.repo.find_tree(self.id)?;
        let decoded = tree.decode()?;
        let entries = decoded
            .entries
            .iter()
            .map(|entry| OwnedTreeEntry {
                name: bstr_bytes(entry.filename),
                mode: entry.mode.value(),
                kind: entry_kind_name(entry.mode.kind()),
                id: entry.oid.to_owned(),
            })
            .collect();
        *self.cache.borrow_mut() = Some(entries);
        Ok(())
    }
}

struct TreeEntryHandle {
    name: Vec<u8>,
    mode: u16,
    kind: &'static str,
    id: ObjectId,
}

struct BlobHandle {
    repo: gix::Repository,
    id: ObjectId,
    cache: RefCell<Option<Vec<u8>>>,
}

impl BlobHandle {
    fn new(repo: &gix::Repository, id: ObjectId) -> Self {
        Self {
            repo: repo.clone(),
            id,
            cache: RefCell::new(None),
        }
    }

    fn bytes(&self) -> Result<Vec<u8>> {
        let cached = self.cache.borrow().clone();
        if let Some(bytes) = cached {
            return Ok(bytes);
        }
        let blob = self.repo.find_blob(self.id)?;
        let bytes = blob.data.clone();
        *self.cache.borrow_mut() = Some(bytes.clone());
        Ok(bytes)
    }
}

#[derive(Clone)]
struct TagFields {
    name: Vec<u8>,
    target_id: ObjectId,
    target_kind: String,
    tagger: Option<SignatureHandle>,
    message: Vec<u8>,
}

struct TagHandle {
    repo: gix::Repository,
    id: ObjectId,
    cache: RefCell<Option<TagFields>>,
}

impl TagHandle {
    fn new(repo: &gix::Repository, id: ObjectId) -> Self {
        Self {
            repo: repo.clone(),
            id,
            cache: RefCell::new(None),
        }
    }

    fn fields(&self) -> Result<TagFields> {
        let cached = self.cache.borrow().clone();
        if let Some(fields) = cached {
            return Ok(fields);
        }
        let tag = self.repo.find_tag(self.id)?;
        let target_id = tag.target_id()?.detach();
        let tagger = tag
            .tagger()?
            .as_ref()
            .map(SignatureHandle::from_ref)
            .transpose()?;
        let decoded = tag.decode()?;
        let fields = TagFields {
            name: bstr_bytes(decoded.name),
            target_id,
            target_kind: decoded.target_kind.to_string(),
            tagger,
            message: bstr_bytes(decoded.message),
        };
        *self.cache.borrow_mut() = Some(fields.clone());
        Ok(fields)
    }
}

impl SignatureHandle {
    fn from_ref(signature: &gix::actor::SignatureRef<'_>) -> Result<Self> {
        let time = signature.time()?;
        Ok(Self {
            name: bstr_bytes(signature.name),
            email: bstr_bytes(signature.email),
            time: time.seconds,
            offset: i64::from(time.offset),
        })
    }
}

/// Return COMMIT's object id.
#[defun]
fn commit_id(commit: &CommitHandle) -> Result<String> {
    Ok(commit.id.to_string())
}

/// Return the id of COMMIT's tree.
#[defun]
fn commit_tree_id(commit: &CommitHandle) -> Result<String> {
    Ok(commit.fields()?.tree_id)
}

/// Return COMMIT's parent ids as a list.
#[defun]
fn commit_parent_ids<'e>(env: &'e Env, commit: &CommitHandle) -> Result<Value<'e>> {
    let parents = commit.fields()?.parent_ids;
    string_list(env, &parents)
}

/// Return COMMIT's author signature.
#[defun(user_ptr)]
fn commit_author(commit: &CommitHandle) -> Result<SignatureHandle> {
    Ok(commit.fields()?.author)
}

/// Return COMMIT's committer signature.
#[defun(user_ptr)]
fn commit_committer(commit: &CommitHandle) -> Result<SignatureHandle> {
    Ok(commit.fields()?.committer)
}

/// Return COMMIT's raw message bytes.
#[defun]
fn commit_message(commit: &CommitHandle) -> Result<Vec<u8>> {
    Ok(commit.fields()?.message)
}

/// Return COMMIT's declared encoding bytes, or nil when it has none.
#[defun]
fn commit_encoding(commit: &CommitHandle) -> Result<Option<Vec<u8>>> {
    Ok(commit.fields()?.encoding)
}

/// Return SIGNATURE's name bytes.
#[defun]
fn signature_name(signature: &SignatureHandle) -> Result<Vec<u8>> {
    Ok(signature.name.clone())
}

/// Return SIGNATURE's email bytes.
#[defun]
fn signature_email(signature: &SignatureHandle) -> Result<Vec<u8>> {
    Ok(signature.email.clone())
}

/// Return SIGNATURE's timestamp in seconds since the Unix epoch.
#[defun]
#[allow(
    clippy::missing_const_for_fn,
    reason = "the defun macro requires a plain function"
)]
fn signature_time(signature: &SignatureHandle) -> Result<i64> {
    Ok(signature.time)
}

/// Return SIGNATURE's UTC offset in seconds.
#[defun]
#[allow(
    clippy::missing_const_for_fn,
    reason = "the defun macro requires a plain function"
)]
fn signature_offset(signature: &SignatureHandle) -> Result<i64> {
    Ok(signature.offset)
}

/// Return TREE's object id.
#[defun]
fn tree_id(tree: &TreeHandle) -> Result<String> {
    Ok(tree.id.to_string())
}

/// Return the number of entries in TREE.
#[defun]
fn tree_length(tree: &TreeHandle) -> Result<i64> {
    tree.ensure_entries()?;
    let len = tree.cache.borrow().as_ref().map_or(0, Vec::len);
    i64::try_from(len)
        .map_err(|_| emacs::Error::msg("tree entry count does not fit an Emacs integer"))
}

/// Return the entry at INDEX in TREE.
#[defun(user_ptr)]
fn tree_elt(tree: &TreeHandle, index: i64) -> Result<TreeEntryHandle> {
    let index = index_of(index)?;
    tree.ensure_entries()?;
    let cache = tree.cache.borrow();
    let entries = cache
        .as_ref()
        .ok_or_else(|| emacs::Error::msg("tree entries were not loaded"))?;
    let entry = entries
        .get(index)
        .ok_or_else(|| emacs::Error::msg(format!("tree index {index} out of range")))?;
    Ok(TreeEntryHandle {
        name: entry.name.clone(),
        mode: entry.mode,
        kind: entry.kind,
        id: entry.id,
    })
}

/// Return the index of NAME bytes in TREE, or nil when it is absent.
#[defun]
fn tree_entry_index(tree: &TreeHandle, name: Vec<u8>) -> Result<Option<i64>> {
    tree.ensure_entries()?;
    let cache = tree.cache.borrow();
    let entries = cache
        .as_ref()
        .ok_or_else(|| emacs::Error::msg("tree entries were not loaded"))?;
    for (index, entry) in entries.iter().enumerate() {
        if entry.name == name {
            return Ok(Some(i64::try_from(index).map_err(|_| {
                emacs::Error::msg("tree entry index does not fit an Emacs integer")
            })?));
        }
    }
    Ok(None)
}

/// Return the filename bytes of ENTRY.
#[defun]
fn tree_entry_name(entry: &TreeEntryHandle) -> Result<Vec<u8>> {
    Ok(entry.name.clone())
}

/// Return the numeric mode of ENTRY.
#[defun]
fn tree_entry_mode(entry: &TreeEntryHandle) -> Result<i64> {
    Ok(i64::from(entry.mode))
}

/// Return the kind of ENTRY.
#[defun]
fn tree_entry_kind(entry: &TreeEntryHandle) -> Result<String> {
    Ok(entry.kind.to_owned())
}

/// Return the object id of ENTRY.
#[defun]
fn tree_entry_id(entry: &TreeEntryHandle) -> Result<String> {
    Ok(entry.id.to_string())
}

/// Return BLOB's object id.
#[defun]
fn blob_id(blob: &BlobHandle) -> Result<String> {
    Ok(blob.id.to_string())
}

/// Return the size in bytes of BLOB's content without reading it.
#[defun]
fn blob_size(blob: &BlobHandle) -> Result<i64> {
    let header = blob.repo.find_header(blob.id)?;
    i64::try_from(header.size())
        .map_err(|_| emacs::Error::msg("blob size does not fit an Emacs integer"))
}

/// Return BLOB's content as a unibyte string.
#[defun]
fn blob_bytes(blob: &BlobHandle) -> Result<Vec<u8>> {
    blob.bytes()
}

/// Return TAG's object id.
#[defun]
fn tag_id(tag: &TagHandle) -> Result<String> {
    Ok(tag.id.to_string())
}

/// Return TAG's name bytes.
#[defun]
fn tag_name(tag: &TagHandle) -> Result<Vec<u8>> {
    Ok(tag.fields()?.name)
}

/// Return the id TAG points to.
#[defun]
fn tag_target_id(tag: &TagHandle) -> Result<String> {
    Ok(tag.fields()?.target_id.to_string())
}

/// Return the kind of object TAG points to.
#[defun]
fn tag_target_kind(tag: &TagHandle) -> Result<String> {
    Ok(tag.fields()?.target_kind)
}

/// Return TAG's raw message bytes.
#[defun]
fn tag_message(tag: &TagHandle) -> Result<Vec<u8>> {
    Ok(tag.fields()?.message)
}

/// Return non-nil when TAG has a tagger.
#[defun]
fn tag_has_tagger(tag: &TagHandle) -> Result<bool> {
    Ok(tag.fields()?.tagger.is_some())
}

/// Return TAG's tagger signature.
#[defun(user_ptr)]
fn tag_tagger(tag: &TagHandle) -> Result<SignatureHandle> {
    tag.fields()?
        .tagger
        .ok_or_else(|| emacs::Error::msg("tag has no tagger"))
}

// Revision walks

struct RevwalkHandle {
    repo: gix::Repository,
    tip: ObjectId,
    sort: String,
    first_parent: bool,
    walk: Option<Walk>,
    cache: Vec<ObjectId>,
    exhausted: bool,
}

fn build_walk(
    repo: &gix::Repository,
    tip: ObjectId,
    sort: &str,
    first_parent: bool,
) -> Result<Walk> {
    let sorting = match sort {
        "breadth-first" => Sorting::BreadthFirst,
        "newest-first" => Sorting::ByCommitTime(CommitTimeOrder::NewestFirst),
        other => {
            return Err(emacs::Error::msg(format!(
                "unknown revwalk sort `{other}` (expected breadth-first, newest-first or \
                 oldest-first)"
            )));
        }
    };
    let find = ShallowFind::new(repo)?;
    let mut walk: Walk = Simple::new([tip], find);
    walk = walk.sorting(sorting)?;
    if first_parent {
        walk = walk.parents(Parents::First);
    }
    Ok(walk)
}

fn commit_timestamp(repo: &gix::Repository, id: ObjectId) -> Result<i64> {
    Ok(repo.find_commit(id)?.time()?.seconds)
}

impl RevwalkHandle {
    fn new(repo: gix::Repository, tip: ObjectId, sort: String, first_parent: bool) -> Result<Self> {
        let eager = sort == "oldest-first" || (first_parent && sort == "newest-first");
        if eager {
            let walk = build_walk(&repo, tip, "breadth-first", first_parent)?;
            let mut commits = Vec::new();
            for info in walk {
                let info = info.map_err(|err| emacs::Error::msg(err.to_string()))?;
                commits.push(info.id);
            }
            let mut timed = Vec::with_capacity(commits.len());
            for id in commits {
                let time = commit_timestamp(&repo, id)?;
                timed.push((time, id));
            }
            if sort == "oldest-first" {
                timed.sort_by_key(|(time, _)| *time);
            } else {
                timed.sort_by_key(|(time, _)| std::cmp::Reverse(*time));
            }
            let cache = timed.into_iter().map(|(_, id)| id).collect();
            return Ok(Self {
                repo,
                tip,
                sort,
                first_parent,
                walk: None,
                cache,
                exhausted: true,
            });
        }
        let walk = build_walk(&repo, tip, &sort, first_parent)?;
        Ok(Self {
            repo,
            tip,
            sort,
            first_parent,
            walk: Some(walk),
            cache: Vec::new(),
            exhausted: false,
        })
    }

    fn fill_to(&mut self, index: usize) -> Result<Option<ObjectId>> {
        while self.cache.len() <= index && !self.exhausted {
            let Some(walk) = self.walk.as_mut() else {
                self.exhausted = true;
                break;
            };
            match walk.next() {
                Some(Ok(info)) => self.cache.push(info.id),
                Some(Err(err)) => {
                    self.exhausted = true;
                    self.walk = None;
                    return Err(emacs::Error::msg(err.to_string()));
                }
                None => {
                    self.exhausted = true;
                    self.walk = None;
                }
            }
        }
        Ok(self.cache.get(index).copied())
    }

    fn fill_all(&mut self) -> Result<()> {
        while !self.exhausted {
            let Some(walk) = self.walk.as_mut() else {
                self.exhausted = true;
                break;
            };
            match walk.next() {
                Some(Ok(info)) => self.cache.push(info.id),
                Some(Err(err)) => {
                    self.exhausted = true;
                    self.walk = None;
                    return Err(emacs::Error::msg(err.to_string()));
                }
                None => {
                    self.exhausted = true;
                    self.walk = None;
                }
            }
        }
        Ok(())
    }
}

/// Create a revwalk from TIP in REPO.
#[defun(user_ptr)]
fn revwalk(
    repo: &RepositoryHandle,
    tip: String,
    sort: Option<String>,
    first_parent: Value<'_>,
) -> Result<RevwalkHandle> {
    let tip = parse_oid(&tip)?;
    let sort = sort.unwrap_or_else(|| "breadth-first".to_owned());
    let first_parent = first_parent.is_not_nil();
    RevwalkHandle::new(repo.repo.clone(), tip, sort, first_parent)
}

/// Return the object id of the commit at INDEX in REVWALK, or nil when exhausted.
#[defun]
fn revwalk_elt(revwalk: &mut RevwalkHandle, index: i64) -> Result<Option<String>> {
    let index = index_of(index)?;
    Ok(revwalk.fill_to(index)?.map(|id| id.to_string()))
}

/// Return the number of commits in REVWALK, consuming the walk.
#[defun]
fn revwalk_length(revwalk: &mut RevwalkHandle) -> Result<i64> {
    revwalk.fill_all()?;
    i64::try_from(revwalk.cache.len())
        .map_err(|_| emacs::Error::msg("commit count does not fit an Emacs integer"))
}

/// Return the number of commits materialized by REVWALK so far.
#[defun]
fn revwalk_cached_length(revwalk: &RevwalkHandle) -> Result<i64> {
    i64::try_from(revwalk.cache.len())
        .map_err(|_| emacs::Error::msg("commit count does not fit an Emacs integer"))
}

/// Return a fresh revwalk with the same tip and options as REVWALK.
#[defun(user_ptr)]
fn revwalk_copy(revwalk: &RevwalkHandle) -> Result<RevwalkHandle> {
    RevwalkHandle::new(
        revwalk.repo.clone(),
        revwalk.tip,
        revwalk.sort.clone(),
        revwalk.first_parent,
    )
}

// Log formatting

enum LogToken {
    Literal(Vec<u8>),
    HashFull,
    HashShort,
    Decorate,
    AuthorName,
    AuthorNameMapped,
    AuthorEmail,
    AuthorEmailMapped,
    AuthorTime,
    AuthorDate,
    CommitterName,
    CommitterNameMapped,
    CommitterEmail,
    CommitterEmailMapped,
    CommitterTime,
    CommitterDate,
    Subject,
    Body,
}

fn log_err(message: impl Into<String>) -> emacs::Error {
    emacs::Error::msg(message.into())
}

const fn parse_hex_digit(byte: u8) -> Option<u8> {
    match byte {
        b'0'..=b'9' => Some(byte - b'0'),
        b'a'..=b'f' => Some(byte - b'a' + 10),
        b'A'..=b'F' => Some(byte - b'A' + 10),
        _ => None,
    }
}

fn parse_log_format(format: &[u8]) -> Result<Vec<LogToken>> {
    let mut tokens = Vec::new();
    let mut literal = Vec::new();
    let flush = |tokens: &mut Vec<LogToken>, literal: &mut Vec<u8>| {
        if !literal.is_empty() {
            tokens.push(LogToken::Literal(std::mem::take(literal)));
        }
    };
    let mut index = 0;
    while index < format.len() {
        if format[index] != b'%' {
            literal.push(format[index]);
            index += 1;
            continue;
        }
        flush(&mut tokens, &mut literal);
        index += 1;
        if index >= format.len() {
            return Err(log_err("log format ends with a bare percent sign"));
        }
        match format[index] {
            b'%' => literal.push(b'%'),
            b'n' => literal.push(b'\n'),
            b'H' => tokens.push(LogToken::HashFull),
            b'h' => tokens.push(LogToken::HashShort),
            b'D' => tokens.push(LogToken::Decorate),
            b's' => tokens.push(LogToken::Subject),
            b'B' => tokens.push(LogToken::Body),
            b'a' => {
                index += 1;
                match format.get(index).copied() {
                    Some(b'N') => tokens.push(LogToken::AuthorNameMapped),
                    Some(b'n') => tokens.push(LogToken::AuthorName),
                    Some(b'E') => tokens.push(LogToken::AuthorEmailMapped),
                    Some(b'e') => tokens.push(LogToken::AuthorEmail),
                    Some(b't') => tokens.push(LogToken::AuthorTime),
                    Some(b'd') => tokens.push(LogToken::AuthorDate),
                    _ => return Err(log_err("unsupported log format token starting with %a")),
                }
            }
            b'c' => {
                index += 1;
                match format.get(index).copied() {
                    Some(b'N') => tokens.push(LogToken::CommitterNameMapped),
                    Some(b'n') => tokens.push(LogToken::CommitterName),
                    Some(b'E') => tokens.push(LogToken::CommitterEmailMapped),
                    Some(b'e') => tokens.push(LogToken::CommitterEmail),
                    Some(b't') => tokens.push(LogToken::CommitterTime),
                    Some(b'd') => tokens.push(LogToken::CommitterDate),
                    _ => return Err(log_err("unsupported log format token starting with %c")),
                }
            }
            b'x' => {
                let Some(high) = format.get(index + 1).copied().and_then(parse_hex_digit) else {
                    return Err(log_err("invalid log format hex escape"));
                };
                let Some(low) = format.get(index + 2).copied().and_then(parse_hex_digit) else {
                    return Err(log_err("invalid log format hex escape"));
                };
                literal.push((high << 4) | low);
                index += 2;
            }
            other => {
                return Err(log_err(format!(
                    "unsupported log format token %{}",
                    char::from(other)
                )));
            }
        }
        index += 1;
    }
    flush(&mut tokens, &mut literal);
    Ok(tokens)
}

const fn is_ascii_whitespace(byte: u8) -> bool {
    matches!(byte, b' ' | b'\t' | b'\r' | 0x0b | 0x0c)
}

fn subject_bytes(message: &[u8]) -> Vec<u8> {
    let mut out = Vec::new();
    let mut started = false;
    for line in message.split(|byte| *byte == b'\n') {
        let line = line.strip_suffix(b"\r").unwrap_or(line);
        let is_blank = line.iter().all(|byte| is_ascii_whitespace(*byte));
        if !started {
            if is_blank {
                continue;
            }
            started = true;
        } else if is_blank {
            break;
        }
        let mut end = line.len();
        while end > 0 && is_ascii_whitespace(line[end - 1]) {
            end -= 1;
        }
        if !out.is_empty() {
            out.push(b' ');
        }
        out.extend_from_slice(&line[..end]);
    }
    out
}

fn peel_commit_id(repo: &gix::Repository, id: ObjectId) -> Option<ObjectId> {
    repo.find_object(id)
        .ok()?
        .peel_to_kind(gix::objs::Kind::Commit)
        .ok()
        .map(|object| object.id)
}

fn resolve_ref_target_id(
    repo: &gix::Repository,
    reference: &gix::Reference<'_>,
    depth: usize,
) -> Option<ObjectId> {
    if depth > 8 {
        return None;
    }
    match reference.target() {
        gix::refs::TargetRef::Object(id) => Some(id.to_owned()),
        gix::refs::TargetRef::Symbolic(name) => {
            let target = repo.find_reference(name).ok()?;
            resolve_ref_target_id(repo, &target, depth + 1)
        }
    }
}

fn collect_decorations(repo: &gix::Repository) -> Result<HashMap<ObjectId, Vec<Vec<u8>>>> {
    use gix::refs::TargetRef;

    let snapshot = repo.config_snapshot();
    if snapshot
        .plumbing()
        .raw_values("log.excludeDecoration")
        .is_ok_and(|values| !values.is_empty())
    {
        return Err(log_err(
            "log.excludeDecoration is not supported by the log fast path",
        ));
    }

    let mut decorations: HashMap<ObjectId, Vec<Vec<u8>>> = HashMap::new();
    let head = repo.head()?;
    let head_ref = head.referent_name().map(|name| name.as_bstr().to_vec());
    if let Some(id) = head.id().map(gix::Id::detach)
        && let Some(commit_id) = peel_commit_id(repo, id)
    {
        let label = if let Some(name) = &head_ref {
            let mut label = b"HEAD -> ".to_vec();
            label.extend_from_slice(name);
            label
        } else {
            b"HEAD".to_vec()
        };
        decorations.entry(commit_id).or_default().push(label);
    }

    let mut refs = Vec::new();
    for reference in repo.references()?.all()? {
        let reference = reference?;
        let name = reference.name().as_bstr().to_vec();
        if head_ref.as_deref() == Some(name.as_slice()) {
            continue;
        }
        let is_displayed = name.starts_with(b"refs/heads/")
            || name.starts_with(b"refs/remotes/")
            || name.starts_with(b"refs/tags/")
            || name == b"refs/stash";
        if !is_displayed {
            continue;
        }
        let id = match reference.target() {
            TargetRef::Object(id) => id.to_owned(),
            TargetRef::Symbolic(_) => resolve_ref_target_id(repo, &reference, 0)
                .ok_or_else(|| log_err("could not resolve symbolic decoration reference"))?,
        };
        refs.push((name, id));
    }
    refs.sort_by(|left, right| right.0.cmp(&left.0));
    for (name, id) in refs {
        let Some(commit_id) = peel_commit_id(repo, id) else {
            continue;
        };
        let mut label = if name.starts_with(b"refs/tags/") {
            b"tag: ".to_vec()
        } else {
            Vec::new()
        };
        label.extend_from_slice(&name);
        decorations.entry(commit_id).or_default().push(label);
    }
    Ok(decorations)
}

fn has_mailmap(repo: &gix::Repository) -> bool {
    if let Some(workdir) = repo.workdir()
        && workdir.join(".mailmap").symlink_metadata().is_ok()
    {
        return true;
    }
    if repo.workdir().is_none()
        && let Ok(mut head) = repo.head()
        && let Ok(commit) = head.peel_to_commit()
        && let Ok(tree) = commit.tree()
        && tree.find_entry(".mailmap").is_some()
    {
        return true;
    }
    let snapshot = repo.config_snapshot();
    for key in ["mailmap.file", "mailmap.blob"] {
        if snapshot
            .plumbing()
            .raw_values(key)
            .is_ok_and(|values| !values.is_empty())
        {
            return true;
        }
    }
    false
}

fn mailmap_file_path(repo: &gix::Repository) -> Result<Option<std::path::PathBuf>> {
    let Some(path) = repo
        .config_snapshot()
        .trusted_path(gix::config::tree::Mailmap::FILE)?
    else {
        return Ok(None);
    };
    if path.is_absolute() {
        Ok(Some(path))
    } else {
        let base = repo.workdir().unwrap_or_else(|| repo.git_dir());
        Ok(Some(base.join(path)))
    }
}

fn ascii_lowercase(bytes: &[u8]) -> Vec<u8> {
    bytes.iter().map(u8::to_ascii_lowercase).collect()
}

struct Mailmap {
    snapshot: gix::mailmap::Snapshot,
    specific: HashMap<(Vec<u8>, Vec<u8>), bool>,
    generic_with_new_email: HashSet<Vec<u8>>,
}

impl Mailmap {
    fn load(repo: &gix::Repository) -> Result<Self> {
        let mut snapshot = gix::mailmap::Snapshot::default();
        let mut blob_id = match repo
            .config_snapshot()
            .string(gix::config::tree::Mailmap::BLOB)
        {
            Some(spec) => Some(repo.rev_parse_single(spec.as_bstr())?.detach()),
            None => None,
        };
        match repo.workdir() {
            None => {
                if blob_id.is_none()
                    && let Ok(mut head) = repo.head()
                    && let Ok(commit) = head.peel_to_commit()
                    && let Ok(tree) = commit.tree()
                    && let Some(entry) = tree.find_entry(".mailmap")
                {
                    blob_id = Some(entry.object_id());
                }
            }
            Some(root) => {
                let path = root.join(".mailmap");
                match std::fs::symlink_metadata(&path) {
                    Ok(metadata) if metadata.file_type().is_symlink() => {
                        return Err(log_err("the worktree .mailmap file is a symlink"));
                    }
                    Ok(_) => {
                        let bytes = std::fs::read(&path).map_err(|err| {
                            log_err(format!("could not read worktree .mailmap: {err}"))
                        })?;
                        snapshot.merge(gix::mailmap::parse_ignore_errors(&bytes));
                    }
                    Err(err) if err.kind() == std::io::ErrorKind::NotFound => {}
                    Err(err) => {
                        return Err(log_err(format!("could not read worktree .mailmap: {err}")));
                    }
                }
            }
        }
        if let Some(id) = blob_id {
            let object = repo.find_object(id)?;
            if object.kind != gix::objs::Kind::Blob {
                return Err(log_err("mailmap.blob is not a blob"));
            }
            snapshot.merge(gix::mailmap::parse_ignore_errors(&object.data));
        }
        if let Some(path) = mailmap_file_path(repo)? {
            let bytes = std::fs::read(&path).map_err(|err| {
                log_err(format!(
                    "unable to open mailmap at {}: {err}",
                    path.display()
                ))
            })?;
            snapshot.merge(gix::mailmap::parse_ignore_errors(&bytes));
        }
        let mut specific = HashMap::new();
        let mut generic_with_new_email = HashSet::new();
        for entry in snapshot.iter() {
            let has_new_email = entry.new_email().is_some();
            let old_email = ascii_lowercase(entry.old_email());
            if let Some(old_name) = entry.old_name() {
                specific.insert((old_email, ascii_lowercase(old_name)), has_new_email);
            } else if has_new_email {
                generic_with_new_email.insert(old_email);
            }
        }
        Ok(Self {
            snapshot,
            specific,
            generic_with_new_email,
        })
    }

    fn has_new_email(&self, signature: gix::actor::SignatureRef<'_>) -> bool {
        let old_email = ascii_lowercase(signature.email);
        let old_name = ascii_lowercase(signature.name);
        self.specific
            .get(&(old_email.clone(), old_name))
            .copied()
            .unwrap_or_else(|| self.generic_with_new_email.contains(&old_email))
    }
}

fn resolved_email<'a>(
    mailmap: Option<&'a Mailmap>,
    signature: gix::actor::SignatureRef<'a>,
    resolved: Option<&gix::mailmap::snapshot::ResolvedSignature<'a>>,
) -> &'a gix::bstr::BStr {
    let Some(email) = resolved.and_then(|resolved| resolved.email) else {
        return signature.email;
    };
    // gix normalizes email case for name-only mappings; Git keeps the original email.
    if email != signature.email
        && email.eq_ignore_ascii_case(signature.email)
        && mailmap.is_some_and(|mailmap| !mailmap.has_new_email(signature))
    {
        return signature.email;
    }
    email
}

fn append_literal(out: &mut Vec<u8>, value: &[u8]) {
    out.extend_from_slice(value);
}

fn log_commit_id(repo: &gix::Repository, id: ObjectId) -> Result<ObjectId> {
    Ok(repo
        .find_object(id)?
        .peel_to_kind(gix::objs::Kind::Commit)?
        .id)
}

fn log_revision(repo: &gix::Repository, spec: &[u8]) -> Result<(ObjectId, Option<ObjectId>)> {
    use gix::revision::plumbing::Spec;

    match repo.rev_parse(gix::bstr::BStr::new(spec))?.detach() {
        Spec::Include(id) => Ok((log_commit_id(repo, id)?, None)),
        Spec::Range { from, to } => {
            Ok((log_commit_id(repo, to)?, Some(log_commit_id(repo, from)?)))
        }
        Spec::Exclude(_)
        | Spec::Merge { .. }
        | Spec::IncludeOnlyParents(_)
        | Spec::ExcludeParents(_) => Err(log_err("unsupported log revision specification")),
    }
}

fn format_commit(
    repo: &gix::Repository,
    cached: &CachedCommit,
    tokens: &[LogToken],
    decorations: Option<&HashMap<ObjectId, Vec<Vec<u8>>>>,
    mailmap: Option<&Mailmap>,
    out: &mut Vec<u8>,
) -> Result<()> {
    let commit = gix::ObjectDetached {
        id: cached.id,
        kind: gix::objs::Kind::Commit,
        data: cached.data.clone(),
    }
    .attach(repo)
    .try_into_commit()?;
    let uses_message = tokens
        .iter()
        .any(|token| matches!(token, LogToken::Subject | LogToken::Body));
    if uses_message {
        let decoded = commit.decode()?;
        if let Some(encoding) = decoded.encoding {
            let bytes: &[u8] = encoding;
            if !bytes.eq_ignore_ascii_case(b"utf-8") && !bytes.eq_ignore_ascii_case(b"utf8") {
                return Err(log_err(
                    "commit encoding conversion is not supported by the log fast path",
                ));
            }
        }
    }
    let author = commit.author()?;
    let committer = commit.committer()?;
    let mapped_author = mailmap.and_then(|mailmap| mailmap.snapshot.try_resolve_ref(author));
    let mapped_committer = mailmap.and_then(|mailmap| mailmap.snapshot.try_resolve_ref(committer));
    let author_name = mapped_author
        .as_ref()
        .and_then(|resolved| resolved.name)
        .unwrap_or(author.name);
    let author_email = resolved_email(mailmap, author, mapped_author.as_ref());
    let committer_name = mapped_committer
        .as_ref()
        .and_then(|resolved| resolved.name)
        .unwrap_or(committer.name);
    let committer_email = resolved_email(mailmap, committer, mapped_committer.as_ref());
    for token in tokens {
        match token {
            LogToken::Literal(bytes) => append_literal(out, bytes),
            LogToken::HashFull => append_literal(out, commit.id.to_string().as_bytes()),
            LogToken::HashShort => {
                let short = commit.id().shorten()?;
                append_literal(out, short.to_string().as_bytes());
            }
            LogToken::Decorate => {
                if let Some(refs) = decorations.and_then(|map| map.get(&commit.id)) {
                    for (index, name) in refs.iter().enumerate() {
                        if index > 0 {
                            append_literal(out, b", ");
                        }
                        append_literal(out, name);
                    }
                }
            }
            LogToken::AuthorName => append_literal(out, author.name.as_ref()),
            LogToken::AuthorNameMapped => append_literal(out, author_name.as_ref()),
            LogToken::AuthorEmail => append_literal(out, author.email.as_ref()),
            LogToken::AuthorEmailMapped => append_literal(out, author_email.as_ref()),
            LogToken::AuthorTime => {
                append_literal(out, author.time()?.seconds.to_string().as_bytes());
            }
            LogToken::AuthorDate => {
                let date = author
                    .time()?
                    .format(gix::date::time::format::DEFAULT)
                    .map_err(|err| log_err(err.to_string()))?;
                append_literal(out, date.as_bytes());
            }
            LogToken::CommitterName => append_literal(out, committer.name.as_ref()),
            LogToken::CommitterNameMapped => append_literal(out, committer_name.as_ref()),
            LogToken::CommitterEmail => append_literal(out, committer.email.as_ref()),
            LogToken::CommitterEmailMapped => append_literal(out, committer_email.as_ref()),
            LogToken::CommitterTime => {
                append_literal(out, committer.time()?.seconds.to_string().as_bytes());
            }
            LogToken::CommitterDate => {
                let date = committer
                    .time()?
                    .format(gix::date::time::format::DEFAULT)
                    .map_err(|err| log_err(err.to_string()))?;
                append_literal(out, date.as_bytes());
            }
            LogToken::Subject => {
                append_literal(out, &subject_bytes(commit.message_raw()?));
            }
            LogToken::Body => append_literal(out, commit.message_raw()?),
        }
    }
    out.push(b'\n');
    Ok(())
}

/// Format a read-only log listing for REPO.
#[defun]
fn log(
    repo: &RepositoryHandle,
    format: Vec<u8>,
    rev: Option<Vec<u8>>,
    max_count: Option<i64>,
    no_walk: Value<'_>,
    decorate_full: Value<'_>,
    _use_mailmap: Value<'_>,
) -> Result<Vec<u8>> {
    let tokens = parse_log_format(&format)?;
    let decorate_full = decorate_full.is_not_nil();
    let has_decorate = tokens
        .iter()
        .any(|token| matches!(token, LogToken::Decorate));
    if has_decorate && !decorate_full {
        return Err(log_err("log format uses %D without --decorate=full"));
    }
    let mailmap = Mailmap::load(&repo.repo)?;
    let max_count = match max_count {
        Some(count) if count < 0 => return Err(log_err("negative log max-count")),
        Some(count) => usize::try_from(count).map_err(|_| log_err("log max-count overflow"))?,
        None => usize::MAX,
    };
    let spec = rev.as_deref().unwrap_or(b"HEAD");
    let (tip, hidden) = log_revision(&repo.repo, spec)?;
    if tokens.is_empty() {
        return Ok(Vec::new());
    }
    let decorations = if has_decorate {
        Some(collect_decorations(&repo.repo)?)
    } else {
        None
    };
    let mut out = Vec::new();
    if no_walk.is_not_nil() {
        if hidden.is_some() {
            return Err(log_err("--no-walk is not supported with revision ranges"));
        }
        if max_count > 0 {
            let commit = cached_commit_data(&repo.repo, tip)?;
            format_commit(
                &repo.repo,
                &commit,
                &tokens,
                decorations.as_ref(),
                Some(&mailmap),
                &mut out,
            )?;
        }
        return Ok(out);
    }
    if max_count == 0 {
        return Ok(out);
    }
    let mut walk = build_walk(&repo.repo, tip, "newest-first", false)?;
    if let Some(hidden) = hidden {
        walk = walk.hide([hidden])?;
    }
    for (count, info) in walk.enumerate() {
        if count >= max_count {
            break;
        }
        let info = info.map_err(|err| log_err(err.to_string()))?;
        let commit = cached_commit_data(&repo.repo, info.id)?;
        format_commit(
            &repo.repo,
            &commit,
            &tokens,
            decorations.as_ref(),
            Some(&mailmap),
            &mut out,
        )?;
    }
    Ok(out)
}

fn branch_output_config_is_default(repo: &gix::Repository) -> bool {
    let snapshot = repo.config_snapshot();
    for key in [
        "branch.sort",
        "column.branch",
        "column.ui",
        "color.branch",
        "color.ui",
    ] {
        if snapshot
            .plumbing()
            .raw_values(key)
            .is_ok_and(|values| !values.is_empty())
        {
            return false;
        }
    }
    true
}

/// Return `branch --merged|--contains REV` output for REPO, or nil when unsupported.
#[defun]
fn branch_related(
    repo: &RepositoryHandle,
    relation: String,
    rev: Vec<u8>,
) -> Result<Option<Vec<u8>>> {
    use gix::refs::TargetRef;

    if !matches!(relation.as_str(), "merged" | "contains") {
        return Err(log_err(format!("unknown branch relation `{relation}`")));
    }
    if !branch_output_config_is_default(&repo.repo) {
        return Ok(None);
    }
    if !repo.repo.worktrees()?.is_empty() {
        return Ok(None);
    }
    let head = repo.repo.head()?;
    if head.is_detached() || head.is_unborn() {
        return Ok(None);
    }
    let Some(head_name) = head.referent_name().map(|name| bstr_bytes(name.as_bstr())) else {
        return Ok(None);
    };
    if !head_name.starts_with(b"refs/heads/") {
        return Ok(None);
    }
    let spec = gix::bstr::BString::from(rev);
    let rev_id = repo
        .repo
        .rev_parse_single(gix::bstr::BStr::new(&spec))?
        .detach();
    let rev_commit = repo
        .repo
        .find_object(rev_id)?
        .peel_to_kind(gix::objs::Kind::Commit)?
        .id;
    let mut branches = Vec::new();
    for reference in repo.repo.references()?.all()? {
        let reference = reference?;
        let full_name = reference.name().as_bstr().to_vec();
        if !full_name.starts_with(b"refs/heads/") {
            continue;
        }
        let TargetRef::Object(target_id) = reference.target() else {
            return Ok(None);
        };
        let branch_commit = repo
            .repo
            .find_object(target_id)?
            .peel_to_kind(gix::objs::Kind::Commit)?
            .id;
        let included = if relation == "merged" {
            repo.repo.is_ancestor(branch_commit, rev_commit)?
        } else {
            repo.repo.is_ancestor(rev_commit, branch_commit)?
        };
        if included {
            let name = full_name[b"refs/heads/".len()..].to_vec();
            let current = full_name == head_name;
            branches.push((name, current));
        }
    }
    branches.sort_by(|left, right| left.0.cmp(&right.0));
    let mut out = Vec::new();
    for (name, current) in branches {
        out.extend_from_slice(if current { b"* " } else { b"  " });
        out.extend_from_slice(&name);
        out.push(b'\n');
    }
    Ok(Some(out))
}

/// Return 0 or 1 for `merge-base --is-ancestor ANCESTOR DESCENDANT`, or nil to fall back.
#[defun]
fn merge_base_is_ancestor(
    repo: &RepositoryHandle,
    ancestor: Vec<u8>,
    descendant: Vec<u8>,
) -> Result<Option<i64>> {
    if graft_file_exists(&repo.repo) || repo.repo.is_shallow()? || has_replace_refs(&repo.repo)? {
        return Ok(None);
    }
    let resolve = |rev: &[u8]| -> Result<Option<ObjectId>> {
        if revision_needs_ref_check(rev) {
            let refs = collect_ref_names(&repo.repo)?;
            if revision_resolves_ambiguously(&repo.repo, rev, &refs) {
                return Ok(None);
            }
        }
        let spec = gix::bstr::BString::from(rev.to_vec());
        let Ok(id) = repo.repo.rev_parse_single(gix::bstr::BStr::new(&spec)) else {
            return Ok(None);
        };
        let Ok(object) = repo.repo.find_object(id.detach()) else {
            return Ok(None);
        };
        let Ok(commit) = object.peel_to_kind(gix::objs::Kind::Commit) else {
            return Ok(None);
        };
        Ok(Some(commit.id))
    };
    let Some(ancestor_id) = resolve(&ancestor)? else {
        return Ok(None);
    };
    let Some(descendant_id) = resolve(&descendant)? else {
        return Ok(None);
    };
    let ancestor = repo.repo.is_ancestor(ancestor_id, descendant_id)?;
    Ok(Some(i64::from(!ancestor)))
}

const NAME_REV_MERGE_TRAVERSAL_WEIGHT: u64 = 65_535;
const NAME_REV_CUTOFF_DATE_SLOP: i64 = 86_400;

struct NameRevCommit {
    time: i64,
    parents: Vec<ObjectId>,
}

#[derive(Clone)]
struct RevName {
    tip_name: Vec<u8>,
    taggerdate: i64,
    generation: u64,
    distance: u64,
    from_tag: bool,
}

struct TagTip {
    full_name: Vec<u8>,
    short_name: Vec<u8>,
    commit_id: Option<ObjectId>,
    taggerdate: i64,
    from_tag: bool,
    deref: bool,
}

struct NameRevContext<'repo> {
    repo: &'repo gix::Repository,
    graph: Option<gix::commitgraph::Graph>,
    shallow: Option<gix::shallow::Commits>,
    cutoff: i64,
    generation_cutoff: u32,
    commits: HashMap<ObjectId, NameRevCommit>,
}

impl<'repo> NameRevContext<'repo> {
    fn new(repo: &'repo gix::Repository, target: ObjectId) -> Result<Self> {
        let graph = repo.commit_graph_if_enabled()?;
        let shallow = repo.shallow_commits()?;
        let cutoff = {
            let time = repo.find_commit(target)?.time()?.seconds;
            if time > NAME_REV_CUTOFF_DATE_SLOP {
                time - NAME_REV_CUTOFF_DATE_SLOP
            } else {
                0
            }
        };
        let generation = graph
            .as_ref()
            .and_then(|graph| graph.commit_by_id(target))
            .map(|commit| commit.generation())
            .filter(|generation| *generation != 0)
            .unwrap_or(gix::commitgraph::GENERATION_NUMBER_INFINITY);
        Ok(Self {
            repo,
            graph,
            shallow,
            cutoff,
            generation_cutoff: generation,
            commits: HashMap::new(),
        })
    }

    fn generation(&self, id: ObjectId) -> u32 {
        self.graph
            .as_ref()
            .and_then(|graph| graph.commit_by_id(id))
            .map(|commit| commit.generation())
            .filter(|generation| *generation != 0)
            .unwrap_or(gix::commitgraph::GENERATION_NUMBER_INFINITY)
    }

    fn commit(&mut self, id: ObjectId) -> Result<NameRevCommit> {
        if let Some(commit) = self.commits.get(&id) {
            return Ok(NameRevCommit {
                time: commit.time,
                parents: commit.parents.clone(),
            });
        }
        let commit = self.repo.find_commit(id)?;
        let time = commit.time()?.seconds;
        let is_shallow = self
            .shallow
            .as_ref()
            .is_some_and(|commits| commits.binary_search(&id).is_ok());
        let parents = if is_shallow {
            Vec::new()
        } else {
            commit.parent_ids().map(gix::Id::detach).collect()
        };
        self.commits.insert(
            id,
            NameRevCommit {
                time,
                parents: parents.clone(),
            },
        );
        Ok(NameRevCommit { time, parents })
    }

    fn before_cutoff(&mut self, id: ObjectId) -> Result<bool> {
        if self.generation_cutoff < gix::commitgraph::GENERATION_NUMBER_INFINITY {
            Ok(self.generation_cutoff != 0 && self.generation(id) < self.generation_cutoff)
        } else {
            Ok(self.commit(id)?.time < self.cutoff)
        }
    }
}

const fn effective_name_distance(name: &RevName) -> u64 {
    name.distance
        + if name.generation > 0 {
            NAME_REV_MERGE_TRAVERSAL_WEIGHT
        } else {
            0
        }
}

const fn is_better_name(
    name: &RevName,
    taggerdate: i64,
    generation: u64,
    distance: u64,
    from_tag: bool,
) -> bool {
    let name_distance = effective_name_distance(name);
    let new_distance = distance
        + if generation > 0 {
            NAME_REV_MERGE_TRAVERSAL_WEIGHT
        } else {
            0
        };
    if from_tag && name.from_tag {
        return name_distance > new_distance;
    }
    if name.from_tag != from_tag {
        return from_tag;
    }
    if name_distance != new_distance {
        return name_distance > new_distance;
    }
    if name.taggerdate != taggerdate {
        return name.taggerdate > taggerdate;
    }
    false
}

fn create_or_update_name(
    names: &mut HashMap<ObjectId, RevName>,
    commit: ObjectId,
    taggerdate: i64,
    generation: u64,
    distance: u64,
    from_tag: bool,
) -> bool {
    if names
        .get(&commit)
        .is_some_and(|name| !is_better_name(name, taggerdate, generation, distance, from_tag))
    {
        return false;
    }
    let name = names.entry(commit).or_insert_with(|| RevName {
        tip_name: Vec::new(),
        taggerdate,
        generation,
        distance,
        from_tag,
    });
    name.taggerdate = taggerdate;
    name.generation = generation;
    name.distance = distance;
    name.from_tag = from_tag;
    true
}

fn parent_name(name: &RevName, parent_number: usize) -> Vec<u8> {
    let tip = name.tip_name.strip_suffix(b"^0").unwrap_or(&name.tip_name);
    let mut out = tip.to_vec();
    if name.generation > 0 {
        out.extend_from_slice(format!("~{}", name.generation).as_bytes());
    }
    out.extend_from_slice(format!("^{parent_number}").as_bytes());
    out
}

fn rev_name(name: &RevName) -> Vec<u8> {
    if name.generation == 0 {
        return name.tip_name.clone();
    }
    let tip = name.tip_name.strip_suffix(b"^0").unwrap_or(&name.tip_name);
    let mut out = tip.to_vec();
    out.extend_from_slice(format!("~{}", name.generation).as_bytes());
    out
}

fn name_rev_walk(
    context: &mut NameRevContext<'_>,
    names: &mut HashMap<ObjectId, RevName>,
    start: ObjectId,
    tip_name: &[u8],
    taggerdate: i64,
    from_tag: bool,
    deref: bool,
) -> Result<()> {
    if context.before_cutoff(start)? {
        return Ok(());
    }
    if !create_or_update_name(names, start, taggerdate, 0, 0, from_tag) {
        return Ok(());
    }
    let start_tip = if deref {
        let mut tip = tip_name.to_vec();
        tip.extend_from_slice(b"^0");
        tip
    } else {
        tip_name.to_vec()
    };
    if let Some(name) = names.get_mut(&start) {
        name.tip_name = start_tip;
    }
    let mut stack = vec![start];
    let mut parents_to_queue = Vec::new();
    while let Some(commit) = stack.pop() {
        let name = names
            .get(&commit)
            .cloned()
            .ok_or_else(|| log_err("missing name-rev state"))?;
        let parents = context.commit(commit)?.parents;
        parents_to_queue.clear();
        for (index, parent) in parents.into_iter().enumerate() {
            let parent_number = index + 1;
            if context.before_cutoff(parent)? {
                continue;
            }
            let (generation, distance) = if parent_number > 1 {
                (0, name.distance + NAME_REV_MERGE_TRAVERSAL_WEIGHT)
            } else {
                (name.generation + 1, name.distance + 1)
            };
            if create_or_update_name(names, parent, taggerdate, generation, distance, from_tag) {
                let parent_tip = if parent_number > 1 {
                    parent_name(&name, parent_number)
                } else {
                    name.tip_name.clone()
                };
                if let Some(parent_name) = names.get_mut(&parent) {
                    parent_name.tip_name = parent_tip;
                }
                parents_to_queue.push(parent);
            }
        }
        while let Some(parent) = parents_to_queue.pop() {
            stack.push(parent);
        }
    }
    Ok(())
}

fn top_level_ref_exists(repo: &gix::Repository, name: &[u8]) -> bool {
    let Ok(relative) = path_from_bytes(name.to_vec()) else {
        return false;
    };
    if relative.is_absolute()
        || relative.components().any(|component| {
            matches!(
                component,
                std::path::Component::ParentDir
                    | std::path::Component::RootDir
                    | std::path::Component::Prefix(_)
            )
        })
    {
        return false;
    }
    let mut bases = vec![repo.git_dir()];
    if repo.common_dir() != repo.git_dir() {
        bases.push(repo.common_dir());
    }
    bases.into_iter().any(|base| {
        std::fs::metadata(base.join(&relative)).is_ok_and(|metadata| metadata.is_file())
    })
}

fn reference_name_exists(repo: &gix::Repository, refs: &HashSet<Vec<u8>>, name: &[u8]) -> bool {
    refs.contains(name) || (!name.starts_with(b"refs/") && top_level_ref_exists(repo, name))
}

fn collect_ref_names(repo: &gix::Repository) -> Result<HashSet<Vec<u8>>> {
    let mut refs = HashSet::new();
    for reference in repo.references()?.all()? {
        refs.insert(reference?.name().as_bstr().to_vec());
    }
    Ok(refs)
}

fn revision_ref_token(rev: &[u8]) -> Option<&[u8]> {
    if rev.is_empty() {
        return None;
    }
    let mut end = rev.len();
    for (index, byte) in rev.iter().enumerate() {
        if matches!(byte, b'~' | b'^' | b':') {
            end = index;
            break;
        }
        if *byte == b'@' && rev.get(index + 1) == Some(&b'{') {
            end = index;
            break;
        }
    }
    let token = &rev[..end];
    (!token.is_empty()).then_some(token)
}

fn is_full_oid_token(token: &[u8]) -> bool {
    matches!(token.len(), 40 | 64) && token.iter().all(u8::is_ascii_hexdigit)
}

fn revision_needs_ref_check(rev: &[u8]) -> bool {
    revision_ref_token(rev)
        .is_some_and(|token| token != b"HEAD" && token != b"@" && !is_full_oid_token(token))
}

fn revision_resolves_ambiguously(
    repo: &gix::Repository,
    rev: &[u8],
    refs: &HashSet<Vec<u8>>,
) -> bool {
    let Some(token) = revision_ref_token(rev) else {
        return false;
    };
    if token == b"HEAD" || token == b"@" || is_full_oid_token(token) {
        return false;
    }
    let mut candidates = Vec::with_capacity(6);
    candidates.push(token.to_vec());
    for prefix in [
        b"refs/".as_slice(),
        b"refs/tags/".as_slice(),
        b"refs/heads/".as_slice(),
        b"refs/remotes/".as_slice(),
    ] {
        let mut name = prefix.to_vec();
        name.extend_from_slice(token);
        candidates.push(name);
    }
    let mut remote_head = b"refs/remotes/".to_vec();
    remote_head.extend_from_slice(token);
    remote_head.extend_from_slice(b"/HEAD");
    candidates.push(remote_head);
    let mut matches = 0;
    for candidate in candidates {
        if reference_name_exists(repo, refs, &candidate) {
            matches += 1;
            if matches > 1 {
                return true;
            }
        }
    }
    false
}

fn shorten_tag_name(repo: &gix::Repository, full_name: &[u8], refs: &HashSet<Vec<u8>>) -> Vec<u8> {
    if let Some(tag) = full_name.strip_prefix(b"refs/tags/") {
        let mut prefixed = Vec::with_capacity(b"refs/".len() + tag.len());
        prefixed.extend_from_slice(b"refs/");
        prefixed.extend_from_slice(tag);
        if !reference_name_exists(repo, refs, tag) && !reference_name_exists(repo, refs, &prefixed)
        {
            return tag.to_vec();
        }
        let mut with_tags = Vec::with_capacity(b"tags/".len() + tag.len());
        with_tags.extend_from_slice(b"tags/");
        with_tags.extend_from_slice(tag);
        if !reference_name_exists(repo, refs, &with_tags) {
            return with_tags;
        }
    }
    full_name.to_vec()
}

fn simple_rev_ref_spec(spec: &[u8]) -> bool {
    if spec.is_empty() || spec.starts_with(b"-") {
        return false;
    }
    if spec.iter().any(|byte| {
        matches!(
            byte,
            b'~' | b'^' | b':' | b' ' | b'\t' | b'\n' | b'\r' | b'\\'
        )
    }) {
        return false;
    }
    if spec.windows(2).any(|window| window == b"..") {
        return false;
    }
    if let Some(prefix) = spec.strip_suffix(b"@{upstream}") {
        return !prefix.is_empty() && !prefix.windows(2).any(|window| window == b"@{");
    }
    !spec.windows(2).any(|window| window == b"@{") && !spec.contains(&b'{')
}

fn ref_candidate_count(repo: &gix::Repository, refs: &HashSet<Vec<u8>>, candidate: &[u8]) -> usize {
    let mut found = HashSet::new();
    for prefix in [
        b"".as_slice(),
        b"refs/".as_slice(),
        b"refs/tags/".as_slice(),
        b"refs/heads/".as_slice(),
        b"refs/remotes/".as_slice(),
    ] {
        let mut name = Vec::with_capacity(prefix.len() + candidate.len());
        name.extend_from_slice(prefix);
        name.extend_from_slice(candidate);
        if refs.contains(&name)
            || (!name.starts_with(b"refs/") && top_level_ref_exists(repo, &name))
        {
            found.insert(name);
        }
    }
    let mut remote_head = b"refs/remotes/".to_vec();
    remote_head.extend_from_slice(candidate);
    remote_head.extend_from_slice(b"/HEAD");
    if refs.contains(&remote_head) {
        found.insert(remote_head);
    }
    found.len()
}

fn shorten_unambiguous_ref_name(
    repo: &gix::Repository,
    full_name: &[u8],
    refs: &HashSet<Vec<u8>>,
) -> Vec<u8> {
    let mut candidates = Vec::new();
    if let Some(short) = full_name
        .strip_prefix(b"refs/heads/")
        .or_else(|| full_name.strip_prefix(b"refs/tags/"))
        .or_else(|| full_name.strip_prefix(b"refs/remotes/"))
    {
        candidates.push(short.to_vec());
        if let Some(with_category) = full_name.strip_prefix(b"refs/") {
            candidates.push(with_category.to_vec());
        }
    } else if let Some(short) = full_name.strip_prefix(b"refs/") {
        candidates.push(short.to_vec());
    }
    candidates.push(full_name.to_vec());
    candidates.dedup();
    for candidate in candidates {
        if ref_candidate_count(repo, refs, &candidate) == 1 {
            return candidate;
        }
    }
    full_name.to_vec()
}

fn subpath_matches(path: &[u8], filter: &[u8]) -> Option<usize> {
    let mut offset = 0;
    loop {
        if gix::glob::wildmatch(
            gix::bstr::BStr::new(filter),
            gix::bstr::BStr::new(&path[offset..]),
            gix::glob::wildmatch::Mode::empty(),
        ) {
            return Some(offset);
        }
        let rest = &path[offset..];
        let slash = rest.iter().position(|byte| *byte == b'/')?;
        offset += slash + 1;
    }
}

fn shorten_name_rev_ref(full_name: &[u8]) -> Vec<u8> {
    full_name
        .strip_prefix(b"refs/heads/")
        .or_else(|| full_name.strip_prefix(b"refs/"))
        .unwrap_or(full_name)
        .to_vec()
}

fn name_rev_ref_matches(full_name: &[u8], pattern: Option<&[u8]>, anchored: bool) -> Result<bool> {
    let Some(pattern) = pattern else {
        return Ok(true);
    };
    if anchored {
        if subpath_matches(full_name, b"*/HEAD").is_some() {
            return Ok(false);
        }
        let mut exclude = Vec::with_capacity(pattern.len() + 2);
        exclude.extend_from_slice(b"*/");
        exclude.extend_from_slice(pattern);
        if subpath_matches(full_name, &exclude).is_some() {
            return Ok(false);
        }
    }
    match subpath_matches(full_name, pattern) {
        Some(0) => Ok(true),
        Some(_) => Err(log_err("subpath ref filters are not supported by name-rev")),
        None => Ok(false),
    }
}

fn sort_name_rev_tips(tips: &mut [TagTip]) {
    tips.sort_by(|left, right| left.full_name.cmp(&right.full_name));
    tips.sort_by(|left, right| {
        right
            .from_tag
            .cmp(&left.from_tag)
            .then_with(|| left.taggerdate.cmp(&right.taggerdate))
    });
}

fn collect_name_rev_tips(
    repo: &gix::Repository,
    pattern: Option<&[u8]>,
    anchored: bool,
) -> Result<Vec<TagTip>> {
    let mut tips = Vec::new();
    for reference in repo.references()?.all()? {
        let mut reference = reference?;
        let full_name = reference.name().as_bstr().to_vec();
        if !name_rev_ref_matches(&full_name, pattern, anchored)? {
            continue;
        }
        let direct_id = reference.try_id().map(gix::Id::detach);
        let id = match direct_id {
            Some(id) => id,
            None => reference.follow_to_object()?.detach(),
        };
        let (commit_id, taggerdate, deref) = peel_name_rev_tip(repo, id)?;
        let short_name = shorten_name_rev_ref(&full_name);
        let from_tag = full_name.starts_with(b"refs/tags/");
        tips.push(TagTip {
            full_name,
            short_name,
            commit_id,
            taggerdate,
            from_tag,
            deref,
        });
    }
    sort_name_rev_tips(&mut tips);
    Ok(tips)
}

fn exact_name_rev_ref(
    repo: &gix::Repository,
    target: ObjectId,
    pattern: Option<&[u8]>,
    anchored: bool,
) -> Result<Option<Vec<u8>>> {
    let mut names = Vec::new();
    for reference in repo.references()?.all()? {
        let mut reference = reference?;
        let full_name = reference.name().as_bstr().to_vec();
        if !name_rev_ref_matches(&full_name, pattern, anchored)? {
            continue;
        }
        let direct_id = reference.try_id().map(gix::Id::detach);
        let id = match direct_id {
            Some(id) => id,
            None => reference.follow_to_object()?.detach(),
        };
        if id == target {
            names.push(full_name);
        }
    }
    match names.len() {
        0 => Ok(None),
        1 => Ok(Some(shorten_name_rev_ref(&names[0]))),
        _ => Err(log_err("multiple refs point at the same object")),
    }
}

fn peel_name_rev_tip(
    repo: &gix::Repository,
    id: ObjectId,
) -> Result<(Option<ObjectId>, i64, bool)> {
    let mut current = id;
    let mut deref = false;
    let mut taggerdate = None;
    loop {
        let object = repo.find_object(current)?;
        match object.kind {
            gix::objs::Kind::Tag => {
                let tag = object.try_into_tag()?;
                let date = tag
                    .tagger()?
                    .and_then(|signature| signature.time().ok())
                    .map_or(0, |time| time.seconds);
                current = tag.target_id()?.detach();
                deref = true;
                taggerdate = Some(date);
            }
            gix::objs::Kind::Commit => {
                let commit_time = object.try_into_commit()?.time()?.seconds;
                break Ok((Some(current), taggerdate.unwrap_or(commit_time), deref));
            }
            gix::objs::Kind::Tree | gix::objs::Kind::Blob => {
                break Ok((None, taggerdate.unwrap_or(0), deref));
            }
        }
    }
}

fn graft_file_exists(repo: &gix::Repository) -> bool {
    let git_dir = repo.git_dir().join("info/grafts");
    let common_dir = repo.common_dir().join("info/grafts");
    std::fs::metadata(&git_dir).is_ok_and(|metadata| metadata.is_file())
        || (common_dir != git_dir
            && std::fs::metadata(&common_dir).is_ok_and(|metadata| metadata.is_file()))
}

fn has_replace_refs(repo: &gix::Repository) -> Result<bool> {
    for reference in repo.references()?.all()? {
        if reference?.name().as_bstr().starts_with(b"refs/replace/") {
            return Ok(true);
        }
    }
    Ok(false)
}

/// Return `(STATUS STDOUT STDERR)` for `describe --long --tags [REV]`.
#[defun]
fn describe_long_tags<'e>(
    env: &'e Env,
    repo: &RepositoryHandle,
    rev: Option<Vec<u8>>,
) -> Result<Value<'e>> {
    let fallback = (-1, Vec::new(), Vec::new());
    if graft_file_exists(&repo.repo) || repo.repo.is_shallow()? || has_replace_refs(&repo.repo)? {
        return triple_value(env, fallback);
    }
    let mut tag_count = 0_usize;
    for reference in repo.repo.references()?.tags()? {
        let reference = reference?;
        if matches!(reference.target(), gix::refs::TargetRef::Symbolic(_)) {
            return triple_value(env, fallback);
        }
        tag_count += 1;
    }
    if tag_count == 0 {
        return triple_value(
            env,
            (
                128,
                Vec::new(),
                b"fatal: No names found, cannot describe anything.\n".to_vec(),
            ),
        );
    }
    let spec = rev.unwrap_or_else(|| b"HEAD".to_vec());
    if revision_needs_ref_check(&spec) {
        let refs = collect_ref_names(&repo.repo)?;
        if revision_resolves_ambiguously(&repo.repo, &spec, &refs) {
            return triple_value(env, fallback);
        }
    }
    let spec_bstring = gix::bstr::BString::from(spec);
    let Ok(rev_id) = repo
        .repo
        .rev_parse_single(gix::bstr::BStr::new(&spec_bstring))
    else {
        return triple_value(env, fallback);
    };
    let Ok(object) = repo.repo.find_object(rev_id.detach()) else {
        return triple_value(env, fallback);
    };
    let Ok(commit) = object.peel_to_kind(gix::objs::Kind::Commit) else {
        return triple_value(env, fallback);
    };
    let Ok(commit) = commit.try_into_commit() else {
        return triple_value(env, fallback);
    };
    let commit_id = commit.id;
    let mut format = match commit
        .describe()
        .names(gix::commit::describe::SelectRef::AllTags)
        .id_as_fallback(false)
        .try_format()
    {
        Ok(Some(format)) => format,
        Ok(None) => {
            let stderr = format!(
                "fatal: No tags can describe '{commit_id}'.\nTry --always, or create some tags.\n"
            )
            .into_bytes();
            return triple_value(env, (128, Vec::new(), stderr));
        }
        Err(_) => return triple_value(env, fallback),
    };
    format.long(true);
    let Some(name) = format.name.as_deref() else {
        return triple_value(env, fallback);
    };
    let mut out = bstr_bytes(name);
    out.extend_from_slice(format!("-{}-g", format.depth).as_bytes());
    let hex = format.id.to_string();
    out.extend_from_slice(&hex.as_bytes()[..format.hex_len.min(hex.len())]);
    out.push(b'\n');
    triple_value(env, (0, out, Vec::new()))
}

fn describe_contains_result(repo: &gix::Repository, rev: &[u8]) -> Result<(i64, Vec<u8>, Vec<u8>)> {
    if graft_file_exists(repo) {
        return Err(log_err(
            "grafts are not supported by the describe fast path",
        ));
    }
    let mut collected_refs = None;
    if revision_needs_ref_check(rev) {
        let refs = collect_ref_names(repo)?;
        if revision_resolves_ambiguously(repo, rev, &refs) {
            return Err(log_err("ambiguous revision name"));
        }
        collected_refs = Some(refs);
    }
    let spec = gix::bstr::BString::from(rev.to_vec());
    let rev_id = repo.rev_parse_single(gix::bstr::BStr::new(&spec))?.detach();
    let target = repo
        .find_object(rev_id)?
        .peel_to_kind(gix::objs::Kind::Commit)?
        .id;
    let mut tags = Vec::new();
    for reference in repo.references()?.tags()? {
        let mut reference = reference?;
        let full_name = reference.name().as_bstr().to_vec();
        let direct_id = reference.try_id().map(gix::Id::detach);
        let id = match direct_id {
            Some(id) => id,
            None => reference.follow_to_object()?.detach(),
        };
        tags.push((full_name, id));
    }
    if tags.is_empty() {
        let stderr = format!("fatal: cannot describe '{target}'\n").into_bytes();
        return Ok((128, Vec::new(), stderr));
    }
    tags.sort_by(|left, right| left.0.cmp(&right.0));
    let refs = match collected_refs {
        Some(refs) => refs,
        None => collect_ref_names(repo)?,
    };
    let mut tips = Vec::with_capacity(tags.len());
    for (full_name, id) in tags {
        let (commit_id, taggerdate, deref) = peel_name_rev_tip(repo, id)?;
        let short_name = shorten_tag_name(repo, &full_name, &refs);
        tips.push(TagTip {
            full_name,
            short_name,
            commit_id,
            taggerdate,
            from_tag: true,
            deref,
        });
    }
    tips.sort_by(|left, right| {
        left.taggerdate
            .cmp(&right.taggerdate)
            .then_with(|| left.full_name.cmp(&right.full_name))
    });
    let mut context = NameRevContext::new(repo, target)?;
    let mut names = HashMap::new();
    for tip in tips {
        if let Some(commit_id) = tip.commit_id {
            name_rev_walk(
                &mut context,
                &mut names,
                commit_id,
                &tip.short_name,
                tip.taggerdate,
                tip.from_tag,
                tip.deref,
            )?;
        }
    }
    if let Some(name) = names.get(&target) {
        let mut stdout = rev_name(name);
        stdout.push(b'\n');
        Ok((0, stdout, Vec::new()))
    } else {
        let stderr = format!("fatal: cannot describe '{target}'\n").into_bytes();
        Ok((128, Vec::new(), stderr))
    }
}

/// Return `(STATUS STDOUT STDERR)` for `describe --contains REV` in REPO.
#[defun]
fn describe_contains<'e>(env: &'e Env, repo: &RepositoryHandle, rev: Vec<u8>) -> Result<Value<'e>> {
    let (status, stdout, stderr) = describe_contains_result(&repo.repo, &rev)?;
    let values = vec![
        status.into_lisp(env)?,
        stdout.into_lisp(env)?,
        stderr.into_lisp(env)?,
    ];
    env.list(&values)
}

fn name_rev_query(
    repo: &gix::Repository,
    rev: &[u8],
    pattern: Option<&[u8]>,
    anchored: bool,
) -> Result<(i64, Vec<u8>, Vec<u8>)> {
    if graft_file_exists(repo) {
        return Err(log_err(
            "grafts are not supported by the name-rev fast path",
        ));
    }
    if revision_needs_ref_check(rev) {
        let refs = collect_ref_names(repo)?;
        if revision_resolves_ambiguously(repo, rev, &refs) {
            return Err(log_err("ambiguous revision name"));
        }
    }
    let spec = gix::bstr::BString::from(rev.to_vec());
    let rev_id = repo.rev_parse_single(gix::bstr::BStr::new(&spec))?.detach();
    let raw = repo.find_object(rev_id)?;
    if raw.kind != gix::objs::Kind::Commit {
        if let Some(short) = exact_name_rev_ref(repo, rev_id, pattern, anchored)? {
            let mut stdout = short;
            stdout.push(b'\n');
            return Ok((0, stdout, Vec::new()));
        }
        let stderr = format!("fatal: cannot describe '{rev_id}'\n").into_bytes();
        return Ok((128, Vec::new(), stderr));
    }
    let tips = collect_name_rev_tips(repo, pattern, anchored)?;
    let mut context = NameRevContext::new(repo, rev_id)?;
    let mut names = HashMap::new();
    for tip in tips {
        if let Some(commit_id) = tip.commit_id {
            name_rev_walk(
                &mut context,
                &mut names,
                commit_id,
                &tip.short_name,
                tip.taggerdate,
                tip.from_tag,
                tip.deref,
            )?;
        }
    }
    if let Some(name) = names.get(&rev_id) {
        let mut stdout = rev_name(name);
        stdout.push(b'\n');
        Ok((0, stdout, Vec::new()))
    } else {
        let stderr = format!("fatal: cannot describe '{rev_id}'\n").into_bytes();
        Ok((128, Vec::new(), stderr))
    }
}

/// Return `(STATUS STDOUT STDERR)` for `name-rev --name-only --no-undefined REV`.
#[defun]
fn name_rev<'e>(
    env: &'e Env,
    repo: &RepositoryHandle,
    rev: Vec<u8>,
    refs: Option<Vec<u8>>,
    anchored: Value<'_>,
) -> Result<Value<'e>> {
    let (status, stdout, stderr) =
        name_rev_query(&repo.repo, &rev, refs.as_deref(), anchored.is_not_nil())?;
    let values = vec![
        status.into_lisp(env)?,
        stdout.into_lisp(env)?,
        stderr.into_lisp(env)?,
    ];
    env.list(&values)
}

fn config_key_bytes(section: &[u8], subsection: Option<&[u8]>, variable: &[u8]) -> Vec<u8> {
    let mut key = Vec::with_capacity(
        section.len() + subsection.map_or(0, |value| value.len() + 1) + variable.len() + 2,
    );
    key.extend(section.iter().map(u8::to_ascii_lowercase));
    if let Some(subsection) = subsection {
        key.push(b'.');
        key.extend_from_slice(subsection);
    }
    key.push(b'.');
    key.extend(variable.iter().map(u8::to_ascii_lowercase));
    key
}

#[derive(Clone)]
struct ParsedConfigEntry {
    source: gix::config::Source,
    key: Vec<u8>,
    value: Option<Vec<u8>>,
}

fn push_parsed_config_entry(
    entries: &mut Vec<ParsedConfigEntry>,
    source: gix::config::Source,
    section: &[u8],
    subsection: Option<&[u8]>,
    variable: &[u8],
    value: Option<&[u8]>,
) {
    entries.push(ParsedConfigEntry {
        source,
        key: config_key_bytes(section, subsection, variable),
        value: value.map(<[u8]>::to_vec),
    });
}

fn config_entries(repo: &gix::Repository) -> Result<Vec<ParsedConfigEntry>> {
    use gix::config::parse::EventRef;

    let snapshot = repo.config_snapshot();
    let mut entries = Vec::new();
    for section in snapshot.plumbing().sections() {
        let source = section.meta().source;
        if source == gix::config::Source::EnvOverride {
            continue;
        }
        let section_bytes = section.to_bstring();
        let events = gix::config::parse::Events::from_bytes(&section_bytes, None)
            .map_err(|err| log_err(err.to_string()))?;
        for parsed_section in events.sections() {
            let EventRef::SectionHeader {
                name: section_name,
                subsection_name,
                separator,
            } = parsed_section.header()
            else {
                continue;
            };
            let subsection_storage = subsection_name.map(|value| {
                let bytes: &[u8] = value;
                let legacy = separator.is_some_and(|separator| {
                    let bytes: &[u8] = separator;
                    bytes == b"."
                });
                if legacy {
                    bytes.iter().map(u8::to_ascii_lowercase).collect()
                } else {
                    bytes.to_vec()
                }
            });
            let subsection_name = subsection_storage.as_deref();
            let mut key: Option<Vec<u8>> = None;
            let mut explicit_value = false;
            let mut value: Option<Vec<u8>> = None;
            let mut partial = Vec::new();
            for event in parsed_section.body() {
                match event {
                    EventRef::SectionValueName(variable) => {
                        if let Some(previous) = key.take() {
                            push_parsed_config_entry(
                                &mut entries,
                                source,
                                section_name,
                                subsection_name,
                                &previous,
                                if explicit_value {
                                    value.as_deref()
                                } else {
                                    None
                                },
                            );
                        }
                        key = Some(variable.as_bytes().to_vec());
                        explicit_value = false;
                        value = None;
                        partial.clear();
                    }
                    EventRef::KeyValueSeparator => explicit_value = true,
                    EventRef::Value(v) => {
                        let normalized = gix::config::value::normalize(v);
                        value = Some(normalized.as_bytes().to_vec());
                    }
                    EventRef::ValueNotDone(v) => partial.extend_from_slice(v.as_bytes()),
                    EventRef::ValueDone(v) => {
                        partial.extend_from_slice(v.as_bytes());
                        let normalized = gix::config::value::normalize(partial.as_slice());
                        value = Some(normalized.as_bytes().to_vec());
                        partial.clear();
                    }
                    EventRef::Comment { .. }
                    | EventRef::SectionHeader { .. }
                    | EventRef::Newline(_)
                    | EventRef::Whitespace(_) => {}
                }
            }
            if let Some(previous) = key {
                push_parsed_config_entry(
                    &mut entries,
                    source,
                    section_name,
                    subsection_name,
                    &previous,
                    if explicit_value {
                        value.as_deref()
                    } else {
                        None
                    },
                );
            }
        }
    }
    Ok(entries)
}

fn add_config_override(entries: &mut Vec<ParsedConfigEntry>, override_entry: &[u8]) -> Result<()> {
    if override_entry.is_empty() {
        return Ok(());
    }
    let (key_bytes, value_bytes) = match override_entry.split_once_str(b"=") {
        Some((key, value)) => (key, Some(value)),
        None => (override_entry, None),
    };
    let Some(first_dot) = key_bytes.iter().position(|byte| *byte == b'.') else {
        return Err(log_err("invalid config override key"));
    };
    let section = &key_bytes[..first_dot];
    let rest = &key_bytes[first_dot + 1..];
    if let Some(last_dot) = rest.iter().rposition(|byte| *byte == b'.') {
        let subsection = &rest[..last_dot];
        let variable = &rest[last_dot + 1..];
        push_parsed_config_entry(
            entries,
            gix::config::Source::Cli,
            section,
            Some(subsection),
            variable,
            value_bytes,
        );
    } else {
        push_parsed_config_entry(
            entries,
            gix::config::Source::Cli,
            section,
            None,
            rest,
            value_bytes,
        );
    }
    Ok(())
}

fn valid_config_section(section: &[u8]) -> bool {
    !section.is_empty()
        && section[0].is_ascii_alphabetic()
        && section
            .iter()
            .all(|byte| byte.is_ascii_alphanumeric() || *byte == b'-')
}

fn valid_config_variable(variable: &[u8]) -> bool {
    !variable.is_empty()
        && variable[0].is_ascii_alphabetic()
        && variable
            .iter()
            .all(|byte| byte.is_ascii_alphanumeric() || *byte == b'-')
}

fn normalize_config_query(key: &[u8]) -> Option<Vec<u8>> {
    let first_dot = key.iter().position(|byte| *byte == b'.')?;
    let section = &key[..first_dot];
    let rest = &key[first_dot + 1..];
    if !valid_config_section(section) || rest.is_empty() {
        return None;
    }
    if let Some(last_dot) = rest.iter().rposition(|byte| *byte == b'.') {
        let subsection = &rest[..last_dot];
        let variable = &rest[last_dot + 1..];
        if !valid_config_variable(variable)
            || subsection
                .iter()
                .any(|byte| matches!(byte, b'\0' | b'\n' | b'\r'))
        {
            return None;
        }
        Some(config_key_bytes(section, Some(subsection), variable))
    } else if valid_config_variable(rest) {
        Some(config_key_bytes(section, None, rest))
    } else {
        None
    }
}

/// Return `config --list -z` output for REPO plus OVERRIDES.
#[defun]
fn config_list(repo: &RepositoryHandle, overrides: Vec<u8>) -> Result<Vec<u8>> {
    let mut entries = config_entries(&repo.repo)?;
    for override_entry in overrides.split(|byte| *byte == 0) {
        add_config_override(&mut entries, override_entry)?;
    }
    let mut out = Vec::new();
    for entry in entries {
        out.extend_from_slice(&entry.key);
        if let Some(value) = entry.value {
            out.push(b'\n');
            out.extend_from_slice(&value);
        }
        out.push(0);
    }
    Ok(out)
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ConfigScope {
    All,
    Local,
    Global,
}

const fn parse_config_scope(scope: &[u8]) -> Option<ConfigScope> {
    match scope {
        b"all" => Some(ConfigScope::All),
        b"local" => Some(ConfigScope::Local),
        b"global" => Some(ConfigScope::Global),
        _ => None,
    }
}

fn config_entries_for_scope(
    repo: &gix::Repository,
    scope: ConfigScope,
    overrides: &[u8],
) -> Result<Vec<ParsedConfigEntry>> {
    let mut entries = config_entries(repo)?;
    entries.retain(|entry| match scope {
        ConfigScope::All => true,
        ConfigScope::Local => entry.source == gix::config::Source::Local,
        ConfigScope::Global => matches!(
            entry.source,
            gix::config::Source::Git | gix::config::Source::User
        ),
    });
    if scope == ConfigScope::All {
        for override_entry in overrides.split(|byte| *byte == 0) {
            add_config_override(&mut entries, override_entry)?;
        }
    }
    Ok(entries)
}

fn config_get_all_triple(
    repo: &gix::Repository,
    key: &[u8],
    scope: ConfigScope,
    overrides: &[u8],
) -> Result<(i64, Vec<u8>, Vec<u8>)> {
    let Some(query) = normalize_config_query(key) else {
        return Ok((-1, Vec::new(), Vec::new()));
    };
    let entries = config_entries_for_scope(repo, scope, overrides)?;
    let mut out = Vec::new();
    let mut found = false;
    for entry in entries {
        if entry.key == query {
            found = true;
            if let Some(value) = entry.value {
                out.extend_from_slice(&value);
            }
            out.push(0);
        }
    }
    if found {
        Ok((0, out, Vec::new()))
    } else {
        Ok((1, Vec::new(), Vec::new()))
    }
}

fn config_get_bool_triple(
    repo: &gix::Repository,
    key: &[u8],
    scope: ConfigScope,
    overrides: &[u8],
) -> Result<(i64, Vec<u8>, Vec<u8>)> {
    let Some(query) = normalize_config_query(key) else {
        return Ok((-1, Vec::new(), Vec::new()));
    };
    let entries = config_entries_for_scope(repo, scope, overrides)?;
    let mut result = None;
    for entry in entries {
        if entry.key != query {
            continue;
        }
        let parsed = match entry.value {
            None => true,
            Some(value) => {
                if let Ok(boolean) = gix::config::Boolean::try_from(gix::bstr::BStr::new(&value)) {
                    boolean.is_true()
                } else {
                    let mut stderr = b"fatal: bad boolean config value '".to_vec();
                    stderr.extend_from_slice(&value);
                    stderr.extend_from_slice(b"' for '");
                    stderr.extend_from_slice(&query);
                    stderr.extend_from_slice(b"'\n");
                    return Ok((128, Vec::new(), stderr));
                }
            }
        };
        result = Some(parsed);
    }
    Ok(match result {
        Some(true) => (0, b"true\n".to_vec(), Vec::new()),
        Some(false) => (0, b"false\n".to_vec(), Vec::new()),
        None => (1, Vec::new(), Vec::new()),
    })
}

/// Return `(STATUS STDOUT STDERR)` for `config --get-all -z --include KEY`.
///
/// `LOCAL_ONLY` restricts the lookup to the local configuration file, ignoring
/// command-line `OVERRIDES`.  A missing key yields status 1 with empty output.
#[defun]
fn config_get_all<'e>(
    env: &'e Env,
    repo: &RepositoryHandle,
    key: Vec<u8>,
    local_only: Value<'_>,
    overrides: Vec<u8>,
) -> Result<Value<'e>> {
    let scope = if local_only.is_not_nil() {
        ConfigScope::Local
    } else {
        ConfigScope::All
    };
    let result = config_get_all_triple(&repo.repo, &key, scope, &overrides)?;
    triple_value(env, result)
}

/// Return `(STATUS STDOUT STDERR)` for `config --get-all -z --include KEY`.
///
/// `SCOPE` is `"all"`, `"local"` or `"global"`.  Only `"all"` applies
/// command-line `OVERRIDES`.  A missing key yields status 1 with empty output.
#[defun]
fn config_get_all_scoped<'e>(
    env: &'e Env,
    repo: &RepositoryHandle,
    key: Vec<u8>,
    scope: Vec<u8>,
    overrides: Vec<u8>,
) -> Result<Value<'e>> {
    let Some(scope) = parse_config_scope(&scope) else {
        return triple_value(env, (-1, Vec::new(), Vec::new()));
    };
    let result = config_get_all_triple(&repo.repo, &key, scope, &overrides)?;
    triple_value(env, result)
}

/// Return `(STATUS STDOUT STDERR)` for `config --bool --include KEY`.
///
/// `SCOPE` is `"all"`, `"local"` or `"global"`.  Only `"all"` applies
/// command-line `OVERRIDES`.
#[defun]
fn config_get_bool<'e>(
    env: &'e Env,
    repo: &RepositoryHandle,
    key: Vec<u8>,
    scope: Vec<u8>,
    overrides: Vec<u8>,
) -> Result<Value<'e>> {
    let Some(scope) = parse_config_scope(&scope) else {
        return triple_value(env, (-1, Vec::new(), Vec::new()));
    };
    let result = config_get_bool_triple(&repo.repo, &key, scope, &overrides)?;
    triple_value(env, result)
}
