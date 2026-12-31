//! The file-system operations that both a routine and an `IO::Path` method
//! expose (`spurt`, `copy`, `rename`/`move`, `rmdir`, `mkdir`, `chmod`): one
//! implementation each, taking paths already resolved against the cwd, so the
//! sub and the method cannot drift apart (#9878). Errors are reported in
//! Rakudo's wording through [`super::fs_errors`].

use super::fs_errors::{failure_of, libuv_text, path_exception, two_path_exception};
use super::fs_syscalls;
use super::*;

/// The permission bits a `mkdir` call asks for: its `$mode` argument
/// (`Int()`-coerced, as Rakudo's signatures do), else `0o777`.
// Cost: O(1).
pub(crate) fn mkdir_mode(arg: Option<&Value>) -> u32 {
    match arg {
        Some(v) if !matches!(v.view(), ValueView::Pair(..)) => crate::runtime::to_int(v) as u32,
        _ => 0o777,
    }
}

/// The permission bits a `chmod` call asks for: its `$mode` argument
/// `Int()`-coerced as Rakudo's signature does, so the string `'0444'` is the
/// decimal 444 (mode `0o674`, the documented trap) and `'0o444'` is 0o444.
/// `None` when the argument cannot be coerced (a `Failure` is the caller's).
// Cost: O(1) for an Int, O(|s|) for a Str.
// Permission bits are a unix concept; both callers are `#[cfg(unix)]`.
#[cfg(unix)]
pub(crate) fn chmod_mode(arg: &Value) -> Option<u32> {
    match arg.view() {
        ValueView::Int(i) => Some(i as u32),
        // An allomorph (e.g. IntStr from `:chmod<0o777>`) carries its
        // already-evaluated integer in the inner value; coerce through it.
        ValueView::Mixin(..) | ValueView::BigInt(_) => Some(crate::runtime::to_int(arg) as u32),
        ValueView::Str(s) => match crate::value::str_numeric::parse_raku_str_to_numeric(&s)?.view()
        {
            ValueView::Int(i) => Some(i as u32),
            _ => None,
        },
        _ => None,
    }
}

impl Interpreter {
    /// Write `content` (a `Str`, or a `Blob` written as-is) to the file at
    /// `path_buf` (already resolved against the cwd): truncating, appending
    /// with `append`, or refusing an existing file with `createonly` (an
    /// `O_EXCL` open, so the check and the create are one step). The one
    /// implementation behind the `spurt` sub and `IO::Path.spurt`. Returns
    /// `True`, or a `Failure` — Rakudo's open error
    /// (`fs_errors::open_failed_failure`) when the file cannot be opened.
    // Cost: O(c), c = the content length in bytes.
    pub(crate) fn spurt_file(
        &self,
        path_buf: &Path,
        content: &Value,
        append: bool,
        createonly: bool,
        enc: Option<&str>,
    ) -> Value {
        use std::io::Write;
        let bytes = if crate::runtime::Interpreter::is_buf_value(content) {
            crate::runtime::Interpreter::extract_buf_raw_bytes(content)
        } else {
            let text = content.to_string_value();
            match enc {
                Some(enc_name) => match self.encode_with_encoding(&text, enc_name) {
                    Ok(mut encoded) => {
                        // utf16 (auto-endian) gets a BOM, as in Raku.
                        let enc_lower = enc_name.to_lowercase();
                        if enc_lower == "utf-16" || enc_lower == "utf16" {
                            let bom: &[u8] = if cfg!(target_endian = "little") {
                                &[0xFF, 0xFE]
                            } else {
                                &[0xFE, 0xFF]
                            };
                            let mut with_bom = Vec::with_capacity(bom.len() + encoded.len());
                            with_bom.extend_from_slice(bom);
                            with_bom.append(&mut encoded);
                            with_bom
                        } else {
                            encoded
                        }
                    }
                    Err(e) => {
                        return io_exception_failure("X::IO::Spurt", e.message.into_owned());
                    }
                },
                None => text.into_bytes(),
            }
        };
        let mut options = fs::OpenOptions::new();
        if append {
            options.append(true).create(true);
        } else if createonly {
            options.write(true).create_new(true);
        } else {
            options.write(true).create(true).truncate(true);
        }
        let mut file = match options.open(path_buf) {
            Ok(file) => file,
            Err(err) => return super::fs_errors::open_failed_failure(path_buf, &err),
        };
        match file.write_all(&bytes) {
            Ok(()) => Value::TRUE,
            Err(err) => io_exception_failure(
                "X::IO::Spurt",
                format!(
                    "Failed to write to file {}: {}",
                    path_buf.to_string_lossy(),
                    super::fs_errors::strerror_text(&err)
                ),
            ),
        }
    }

    /// `copy` / `IO::Path.copy`: copy the file at `from` to `to` (both already
    /// resolved against the cwd). The one implementation behind the sub and
    /// the method. Returns `True`, or a `Failure` carrying `X::IO::Copy` in
    /// Rakudo's wording (`fs_errors::two_path_exception`).
    // Cost: O(b), b = the source file's size in bytes.
    pub(crate) fn copy_file_op(&self, from: &Path, to: &Path, createonly: bool) -> Value {
        match copy_file_reason(from, to, createonly) {
            Ok(()) => Value::TRUE,
            Err(reason) => failure_of(two_path_exception("X::IO::Copy", "copy", from, to, &reason)),
        }
    }


    /// `rename` / `move` and their `IO::Path` methods: move the file at `from`
    /// to `to` (both already resolved against the cwd). `rename` is one
    /// `rename(2)`; `move` is `move_file`. Returns `True`, or a `Failure`
    /// carrying `X::IO::Rename` / `X::IO::Move`.
    // Cost: O(1) for `rename`; as `move_file` for `move`.
    pub(crate) fn rename_file_op(
        &self,
        verb: &str,
        from: &Path,
        to: &Path,
        createonly: bool,
    ) -> Value {
        let class_name = if verb == "move" {
            "X::IO::Move"
        } else {
            "X::IO::Rename"
        };
        let fail =
            |reason: &str| failure_of(two_path_exception(class_name, verb, from, to, reason));
        if createonly && to.exists() {
            return fail(":createonly specified and destination exists");
        }
        if verb == "move" && from == to {
            return fail("source and target are the same");
        }
        let moved = if verb == "move" {
            move_file(from, to, createonly)
        } else {
            fs_syscalls::rename_path(from, to)
        };
        match moved {
            Ok(()) => Value::TRUE,
            Err(reason) => fail(&reason),
        }
    }

    /// `IO::Path.rmdir`: remove the empty directory at `path` (already
    /// resolved against the cwd). Returns `True`, or a `Failure` carrying
    /// `X::IO::Rmdir`.
    // Cost: O(1) plus one `rmdir(2)`.
    pub(crate) fn rmdir_op(&self, path: &Path) -> Value {
        match fs_syscalls::remove_dir(path) {
            Ok(()) => Value::TRUE,
            Err(os_error) => {
                let message = format!(
                    "Failed to remove the directory '{}': {}",
                    path.to_string_lossy(),
                    os_error
                );
                failure_of(path_exception(
                    "X::IO::Rmdir",
                    message,
                    path,
                    &os_error,
                    &[],
                ))
            }
        }
    }

    /// `mkdir` / `IO::Path.mkdir`: create the directory at `path` (already
    /// resolved against the cwd) and any missing parents, with permission
    /// bits `mode`. On failure, the `X::IO::Mkdir` exception, for the caller
    /// to throw or wrap.
    // Cost: O(d), d = the number of missing path components.
    pub(crate) fn mkdir_op(&self, path: &Path, mode: u32) -> Result<(), Value> {
        fs_syscalls::make_dir_all(path, mode).map_err(|os_error| {
            let message = format!(
                "Failed to create directory '{}' with mode '0o{:o}': {}",
                path.to_string_lossy(),
                mode,
                os_error
            );
            path_exception(
                "X::IO::Mkdir",
                message,
                path,
                &os_error,
                &[("mode", Value::int(i64::from(mode)))],
            )
        })
    }

    /// `IO::Path.chmod`: set the permission bits of `path` (already resolved
    /// against the cwd) to `mode`. Returns `True`, or a `Failure` carrying
    /// `X::IO::Chmod`.
    // Cost: O(1) plus one `chmod(2)`.
    #[cfg(unix)]
    pub(crate) fn chmod_op(&self, path: &Path, mode: u32) -> Value {
        match fs_syscalls::set_mode(path, mode) {
            Ok(()) => Value::TRUE,
            Err(os_error) => {
                let message = format!(
                    "Failed to set the mode of '{}' to '0o{:o}': {}",
                    path.to_string_lossy(),
                    mode,
                    os_error
                );
                failure_of(path_exception(
                    "X::IO::Chmod",
                    message,
                    path,
                    &os_error,
                    &[("mode", Value::int(i64::from(mode)))],
                ))
            }
        }
    }
}

/// Rakudo's `move`: copy, then delete the source. So a link at `to` is written
/// through, and a directory on either side, also behind a link, is refused. A
/// plain file with nothing at `to` is renamed, which comes to the same.
// Cost: O(1) for that rename; O(b) for a copy, b = the source's size in bytes.
fn move_file(from: &Path, to: &Path, createonly: bool) -> Result<(), String> {
    let is_link = |path: &Path| fs::symlink_metadata(path).is_ok_and(|meta| meta.is_symlink());
    let to_is_free = fs::symlink_metadata(to).is_err();
    // `to` is a link to the source, or the source by another path: rakudo
    // deletes the source, and with it the contents. Here the file takes the
    // place of the link, and a rename to itself changes nothing (but the case
    // of the name, where the file system ignores that).
    let links_back = is_link(to) && !is_link(from) && !from.is_dir() && is_same_file(from, to);
    let is_kept = links_back || from != to && !from.is_dir() && is_same_entry(from, to);
    if is_kept && createonly {
        return copy_file_reason(from, to, createonly);
    }
    let renames = is_kept || to_is_free && from.is_file() && !is_link(from);
    if renames && fs_syscalls::rename_path(from, to).is_ok() {
        return Ok(());
    }
    copy_file_reason(from, to, createonly)?;
    fs::remove_file(from).map_err(|err| format!("Failed to delete file: {}", libuv_text(&err)))
}

/// Whether two paths name one directory entry (`f` and `d/../f`), so that
/// deleting the one deletes the other. A hard link is another entry.
// Cost: O(p), p = the parts of the paths, one lookup each.
fn is_same_entry(a: &Path, b: &Path) -> bool {
    let entry = |path: &Path| {
        let directory = match path.parent() {
            Some(parent) if parent.as_os_str().is_empty() => Path::new("."),
            Some(parent) => parent,
            None => return None,
        };
        Some((fs::canonicalize(directory).ok()?, path.file_name()?.to_owned()))
    };
    let (Some((dir_a, name_a)), Some((dir_b, name_b))) = (entry(a), entry(b)) else {
        return false;
    };
    // Names that differ in case only are one entry on some file systems.
    dir_a == dir_b
        && fs::symlink_metadata(b).is_ok()
        && (name_a == name_b
            || name_a.to_string_lossy().to_lowercase() == name_b.to_string_lossy().to_lowercase()
                && is_same_file(a, b)
                && !lists_both(&dir_a, &name_b, &name_a))
}

/// Whether `directory` lists both names as entries of their own.
// Cost: O(e), e = entries of the directory.
fn lists_both(directory: &Path, first: &std::ffi::OsStr, second: &std::ffi::OsStr) -> bool {
    let Ok(entries) = fs::read_dir(directory) else {
        return false;
    };
    entries
        .flatten()
        .filter(|entry| entry.file_name() == first || entry.file_name() == second)
        .count()
        == 2
}

/// Whether two paths reach one file, through links of either kind.
// Cost: O(1), two `stat(2)`.
fn is_same_file(a: &Path, b: &Path) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        let id = |path: &Path| fs::metadata(path).ok().map(|meta| (meta.dev(), meta.ino()));
        id(a).is_some_and(|a| id(b) == Some(a))
    }
    #[cfg(not(unix))]
    {
        fs::canonicalize(a).is_ok_and(|a| fs::canonicalize(b).is_ok_and(|b| a == b))
    }
}

/// The copy itself, answering the `os-error` text on failure (also a step of
/// `move`). A copy onto the source itself is refused; onto a link to the
/// source it changes nothing, as writing would truncate the file first.
// Cost: O(b), b = the source file's size in bytes.
pub(crate) fn copy_file_reason(from: &Path, to: &Path, createonly: bool) -> Result<(), String> {
    if createonly && to.exists() {
        return Err(":createonly specified and destination exists".to_string());
    }
    if from == to {
        return Err("source and target are the same".to_string());
    }
    // libuv refuses a directory on either side with EISDIR; `fs::copy`
    // reports a directory source as a generic "not a regular file".
    if from.is_dir() || to.is_dir() {
        return Err("Failed to copy file: illegal operation on a directory".to_string());
    }
    if is_same_file(from, to) {
        return Ok(());
    }
    fs::copy(from, to)
        .map(|_| ())
        .map_err(|err| format!("Failed to copy file: {}", libuv_text(&err)))
}
