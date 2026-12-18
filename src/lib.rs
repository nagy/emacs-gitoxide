//! Emacs dynamic module exposing read-only gitoxide repository inspection.
//!
//! The Elisp package `gitoxide-core.el` loads the shared object and exposes
//! these functions as `gitoxide-core-*`. Repositories, refs, commits, trees,
//! tree entries, blobs, tags and revwalks are opaque user pointers; the
//! `gitoxide` package wraps them in `cl-defstruct` types and resolves their
//! fields lazily.
//!
//! All operations are read-only: the module never writes refs, the index,
//! the worktree or the object database. Git byte data crosses the FFI as
//! unibyte strings, preserving non-UTF-8 names and messages losslessly.

#![deny(unsafe_code)]

use std::{cell::RefCell, collections::HashMap};

use emacs::{Env, IntoLisp, Result, Value, defun};
use gix::{
    ObjectId,
    objs::{Find, WriteTo},
    traverse::commit::{
        Parents, Simple,
        simple::{CommitTimeOrder, Sorting},
    },
};

emacs::plugin_is_GPL_compatible!();

#[emacs::module(
    name = "gitoxide-core-module",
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

struct RepositoryHandle {
    repo: gix::Repository,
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

/// Resolve revision specification SPEC and return its abbreviated object id.
#[defun]
fn short_id(repo: &RepositoryHandle, spec: Vec<u8>) -> Result<String> {
    let spec = gix::bstr::BString::from(spec);
    let id = repo.repo.rev_parse_single(gix::bstr::BStr::new(&spec))?;
    Ok(id.shorten()?.to_string())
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
    AuthorEmail,
    AuthorTime,
    AuthorDate,
    CommitterName,
    CommitterEmail,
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

fn parse_log_format(format: &[u8]) -> Result<(Vec<LogToken>, bool)> {
    let mut tokens = Vec::new();
    let mut literal = Vec::new();
    let mut mailmap_sensitive = false;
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
                    Some(b'N') => {
                        mailmap_sensitive = true;
                        tokens.push(LogToken::AuthorName);
                    }
                    Some(b'n') => tokens.push(LogToken::AuthorName),
                    Some(b'E') => {
                        mailmap_sensitive = true;
                        tokens.push(LogToken::AuthorEmail);
                    }
                    Some(b'e') => tokens.push(LogToken::AuthorEmail),
                    Some(b't') => tokens.push(LogToken::AuthorTime),
                    Some(b'd') => tokens.push(LogToken::AuthorDate),
                    _ => return Err(log_err("unsupported log format token starting with %a")),
                }
            }
            b'c' => {
                index += 1;
                match format.get(index).copied() {
                    Some(b'N') => {
                        mailmap_sensitive = true;
                        tokens.push(LogToken::CommitterName);
                    }
                    Some(b'n') => tokens.push(LogToken::CommitterName),
                    Some(b'E') => {
                        mailmap_sensitive = true;
                        tokens.push(LogToken::CommitterEmail);
                    }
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
    Ok((tokens, mailmap_sensitive))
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
            if name.starts_with(b"refs/notes/") {
                continue;
            }
            return Err(log_err("unsupported decoration reference"));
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

fn append_literal(out: &mut Vec<u8>, value: &[u8]) {
    out.extend_from_slice(value);
}

fn format_commit(
    commit: &gix::Commit<'_>,
    tokens: &[LogToken],
    decorations: Option<&HashMap<ObjectId, Vec<Vec<u8>>>>,
    out: &mut Vec<u8>,
) -> Result<()> {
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
            LogToken::AuthorEmail => append_literal(out, author.email.as_ref()),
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
            LogToken::CommitterEmail => append_literal(out, committer.email.as_ref()),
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
    use_mailmap: Value<'_>,
) -> Result<Vec<u8>> {
    let (tokens, mailmap_sensitive) = parse_log_format(&format)?;
    let decorate_full = decorate_full.is_not_nil();
    let has_decorate = tokens
        .iter()
        .any(|token| matches!(token, LogToken::Decorate));
    if has_decorate && !decorate_full {
        return Err(log_err("log format uses %D without --decorate=full"));
    }
    if (use_mailmap.is_not_nil() || mailmap_sensitive) && has_mailmap(&repo.repo) {
        return Err(log_err("mailmap is not supported by the log fast path"));
    }
    let max_count = match max_count {
        Some(count) if count < 0 => return Err(log_err("negative log max-count")),
        Some(count) => usize::try_from(count).map_err(|_| log_err("log max-count overflow"))?,
        None => usize::MAX,
    };
    let spec = rev.as_deref().unwrap_or(b"HEAD");
    let id = repo
        .repo
        .rev_parse_single(gix::bstr::BStr::new(spec))?
        .detach();
    let tip = repo
        .repo
        .find_object(id)?
        .peel_to_kind(gix::objs::Kind::Commit)?
        .id;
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
        if max_count > 0 {
            let commit = repo.repo.find_commit(tip)?;
            format_commit(&commit, &tokens, decorations.as_ref(), &mut out)?;
        }
        return Ok(out);
    }
    if max_count == 0 {
        return Ok(out);
    }
    let walk = build_walk(&repo.repo, tip, "newest-first", false)?;
    for (count, info) in walk.enumerate() {
        if count >= max_count {
            break;
        }
        let info = info.map_err(|err| log_err(err.to_string()))?;
        let commit = repo.repo.find_commit(info.id)?;
        format_commit(&commit, &tokens, decorations.as_ref(), &mut out)?;
    }
    Ok(out)
}
