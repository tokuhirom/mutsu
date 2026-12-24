use super::*;
use crate::value::AttrMap;

impl Interpreter {
    /// The path of an `IO::Path` receiver (its `path` attribute) and that path
    /// resolved against the cwd, which a mutation acts on.
    fn io_path_resolved(&self, attributes: &AttrMap) -> (String, PathBuf) {
        let p = attributes
            .get("path")
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        let path_buf = self.resolve_io_path_buf(attributes, &p);
        (p, path_buf)
    }

    /// The destination of a `copy` / `move` / `rename`: an `IO::Path` argument
    /// resolves against its own `CWD` (a path built as `$dir.add($name)` from a
    /// `chdir`-relative directory keeps the directory it was made under), anything
    /// else against the cwd as a plain string does.
    // Cost: O(p), p = the destination path length.
    fn io_path_destination(&self, arg: Option<&Value>, text: &str) -> PathBuf {
        if let Some(ValueView::Instance { attributes, .. }) = arg.map(Value::view)
            && attributes.as_map().get(crate::sym!("path")).is_some()
        {
            return self.resolve_io_path_buf(&attributes.as_map(), text);
        }
        self.resolve_path(text)
    }

    /// `IO::Path.spurt($content, :append, :createonly, :enc)`: write the content
    /// in one go. No `io_handles` entry: it opens, writes and drops its file.
    /// The encoding lookup (`encode_with_encoding`) reads the VM-owned
    /// encoding registry.
    // Cost: O(p + c), p = path length, c = content bytes written.
    pub(crate) fn io_path_spurt(&self, attributes: &AttrMap, args: &[Value]) -> Value {
        let (_, path_buf) = self.io_path_resolved(attributes);
        let content_value = args.first().cloned().unwrap_or(Value::str(String::new()));
        let mut append = false;
        let mut createonly = false;
        let mut enc: Option<String> = None;
        for arg in args.iter().skip(1) {
            if let ValueView::Pair(key, val) = arg.view() {
                match key.as_str() {
                    "append" => append = val.truthy(),
                    "createonly" => createonly = val.truthy(),
                    "enc" => enc = crate::runtime::methods_string_encoding::encoding_option(val),
                    _ => {}
                }
            }
        }
        self.spurt_file(&path_buf, &content_value, append, createonly, enc.as_deref())
    }

    /// `IO::Path.mkdir($mode)`: make the directory (and its missing parents)
    /// and answer `receiver`, or a `Failure` carrying the `X::IO::Mkdir`.
    // Cost: O(p) plus one mkdir(2) per missing parent, p = path length.
    pub(crate) fn io_path_mkdir(
        &self,
        attributes: &AttrMap,
        args: &[Value],
        receiver: Value,
    ) -> Value {
        let (_, path_buf) = self.io_path_resolved(attributes);
        match self.mkdir_op(&path_buf, super::fs_ops::mkdir_mode(args.first())) {
            Ok(()) => receiver,
            Err(exception) => super::fs_errors::failure_of(exception),
        }
    }

    /// `IO::Path.rmdir`.
    // Cost: O(p) plus one rmdir(2), p = path length.
    pub(crate) fn io_path_rmdir(&self, attributes: &AttrMap) -> Value {
        let (_, path_buf) = self.io_path_resolved(attributes);
        self.rmdir_op(&path_buf)
    }

    /// `IO::Path.unlink`. Per raku, it returns True on success and when the
    /// file did not exist (it is already gone, as the `unlink` sub also
    /// reports), and fails softly (a Failure carrying X::IO::Unlink) for any
    /// other error (e.g. the path is a directory) so `without`/`try` can handle
    /// it rather than the method throwing.
    // Cost: O(p) plus one unlink(2), p = path length.
    pub(crate) fn io_path_unlink(&self, attributes: &AttrMap) -> Value {
        let (p, path_buf) = self.io_path_resolved(attributes);
        match super::fs_syscalls::unlink_file(&path_buf) {
            Ok(()) => Value::TRUE,
            Err(reason) => {
                // Rakudo reports libuv's wording ("illegal operation on a
                // directory" for a directory target).
                let msg = format!(
                    "Failed to remove the file '{}': {}",
                    crate::runtime::io_env::stringify_path(&path_buf),
                    reason
                );
                let mut ex_attrs = HashMap::new();
                ex_attrs.insert("message".to_string(), Value::str_from(&msg));
                ex_attrs.insert("path".to_string(), Value::str_from(&p));
                let ex = Value::make_instance(crate::sym!("X::IO::Unlink"), ex_attrs);
                let mut failure_attrs = HashMap::new();
                failure_attrs.insert("exception".to_string(), ex);
                Value::make_instance(crate::sym!("Failure"), failure_attrs)
            }
        }
    }

    /// `IO::Path.chmod($mode)`.
    // Cost: O(p) plus one chmod(2), p = path length.
    pub(crate) fn io_path_chmod(
        &self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Permission bits are a unix concept; everything below the gate
        // compiles only where it can run (wasm32 is not unix).
        #[cfg(not(unix))]
        {
            let _ = (attributes, args);
            Err(RuntimeError::new("chmod not supported on this platform"))
        }
        #[cfg(unix)]
        {
            let (_, path_buf) = self.io_path_resolved(attributes);
            let mode_value = args
                .first()
                .cloned()
                .ok_or_else(|| RuntimeError::new("chmod requires mode"))?;
            if let Some(err) = self.failure_to_runtime_error_if_unhandled(&mode_value) {
                return Err(err);
            }
            let Some(mode_int) = super::fs_ops::chmod_mode(&mode_value) else {
                return Err(RuntimeError::new(format!(
                    "Invalid mode: {}",
                    mode_value.to_string_value()
                )));
            };
            Ok(self.chmod_op(&path_buf, mode_int))
        }
    }

    /// `IO::Path.chown(:uid, :gid)`.
    // Cost: O(p) plus one chown(2), p = path length.
    pub(crate) fn io_path_chown(
        &self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let ids = self.chown_ids(args)?;
        let (p, path_buf) = self.io_path_resolved(attributes);
        Self::chown_path(&p, &path_buf, ids)
    }

    /// The `:uid` / `:gid` of a `chown` call, `args` its named arguments; an
    /// id not given is left unchanged.
    // Cost: O(a), a = arguments.
    pub(crate) fn chown_ids(&self, args: &[Value]) -> Result<ChownIds, RuntimeError> {
        let mut ids = ChownIds {
            uid: None,
            gid: None,
        };
        for arg in args {
            let ValueView::Pair(name, value) = arg.view() else {
                return Err(RuntimeError::new("chown accepts only named uid and gid"));
            };
            if let Some(err) = self.failure_to_runtime_error_if_unhandled(value) {
                return Err(err);
            }
            let ValueView::Int(number) = value.view() else {
                return Err(RuntimeError::new(format!("chown {} must be an Int", name)));
            };
            match name.as_str() {
                "uid" => ids.uid = Some(number),
                "gid" => ids.gid = Some(number),
                _ => {
                    return Err(RuntimeError::new(format!(
                        "Unknown chown argument: {}",
                        name
                    )));
                }
            }
        }
        Ok(ids)
    }

    /// Change the owner of `path_buf` (shown as `shown` in a failure) to
    /// `ids`: `True`, or an `X::IO::Chown` failure. The one chown of both
    /// `IO::Path.chown` and `sub chown`.
    // Cost: O(p) plus one chown(2), p = path length.
    pub(crate) fn chown_path(
        shown: &str,
        path_buf: &std::path::Path,
        ids: ChownIds,
    ) -> Result<Value, RuntimeError> {
        #[cfg(not(unix))]
        {
            let _ = (shown, path_buf, ids);
            Err(RuntimeError::new("chown not supported on this platform"))
        }
        #[cfg(unix)]
        {
            use std::ffi::CString;
            use std::os::unix::ffi::OsStrExt;

            let uid = ids.uid.map_or(!0 as libc::uid_t, |id| id as libc::uid_t);
            let gid = ids.gid.map_or(!0 as libc::gid_t, |id| id as libc::gid_t);
            let cpath = CString::new(path_buf.as_os_str().as_bytes())
                .map_err(|_| RuntimeError::new("chown path contains a NUL byte"))?;
            // SAFETY: `cpath` is a NUL-terminated C string that outlives the call.
            if unsafe { libc::chown(cpath.as_ptr(), uid, gid) } == 0 {
                Ok(Value::TRUE)
            } else {
                Ok(io_exception_failure(
                    "X::IO::Chown",
                    format!(
                        "Failed to change owner of '{}': {}",
                        shown,
                        std::io::Error::last_os_error()
                    ),
                ))
            }
        }
    }

    /// `IO::Path.copy($dest, :createonly)`, `rename` and `move` (named by
    /// `method`, which the failure messages use): resolve the receiver's path
    /// and the destination against the cwd, then one syscall. No `io_handles`.
    // Cost: O(p + d) plus one syscall (a copy reads and writes the file), p, d
    // = path lengths.
    pub(crate) fn io_path_copy_or_move(
        &self,
        attributes: &AttrMap,
        method: &str,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (_, path_buf) = self.io_path_resolved(attributes);
        let dest = args
            .first()
            .map(|v| v.to_string_value())
            .ok_or_else(|| RuntimeError::new(format!("{} requires destination", method)))?;
        let createonly = crate::runtime::call_helpers::named_bool(args, "createonly");
        let dest_buf = self.io_path_destination(args.first(), &dest);
        Ok(if method == "copy" {
            self.copy_file_op(&path_buf, &dest_buf, createonly)
        } else {
            self.rename_file_op(method, &path_buf, &dest_buf, createonly)
        })
    }

    /// `IO::Path.symlink($name, :absolute)`: create a symlink named `$name`
    /// pointing to the receiver (the target). `:absolute` defaults to True;
    /// `:!absolute` uses the original path string.
    // Cost: O(p + n) plus one symlink(2), p, n = path lengths.
    pub(crate) fn io_path_symlink(
        &self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // Platforms with no symlink syscall refuse before touching the
        // args, so the rest compiles only where it can run.
        #[cfg(not(any(unix, windows)))]
        {
            let _ = (attributes, args);
            Err(RuntimeError::new("symlink not supported on this platform"))
        }
        #[cfg(any(unix, windows))]
        {
            let (p, path_buf) = self.io_path_resolved(attributes);
            let link_name = args
                .first()
                .map(|v| v.to_string_value())
                .ok_or_else(|| RuntimeError::new("symlink requires a link name"))?;
            let absolute = crate::runtime::call_helpers::named_value(args, "absolute")
                .map(|v| v.truthy())
                .unwrap_or(true);
            let target_for_symlink = if absolute {
                path_buf.clone()
            } else {
                std::path::PathBuf::from(&p)
            };
            Ok(self.symlink_op(&path_buf, &target_for_symlink, &link_name))
        }
    }

    /// `IO::Path.readlink($CWD?)`: a symlink's target as the link holds it,
    /// with the link's directory (or `$CWD`) as its `CWD`. A path that is not a symlink answers itself,
    /// absolute; a missing one is the `X::IO::DoesNotExist` Failure of `.l`.
    // Cost: O(p + t) plus one lstat(2) and one readlink(2), p, t = path lengths.
    pub(crate) fn io_path_readlink(
        &self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (written, path_buf) = self.io_path_resolved(attributes);
        let abs = crate::runtime::io_env::stringify_path(&path_buf);
        let Ok(meta) = fs::symlink_metadata(&path_buf) else {
            return Ok(super::helpers::io_path_missing_failure(&abs, "l"));
        };
        if !meta.file_type().is_symlink() {
            return Ok(self.make_io_path_instance(&abs));
        }
        let target = fs::read_link(&path_buf).map_err(|e| {
            RuntimeError::new(format!("Failed to readlink file: {e}"))
        })?;
        let target = crate::runtime::io_env::stringify_path(&target);
        let cwd = match args.first() {
            Some(cwd) => cwd.to_string_value(),
            // The directory of the link as written: `tmp` for `tmp/link`.
            None => match std::path::Path::new(&written).parent() {
                None => "/".to_string(),
                Some(dir) if dir.as_os_str().is_empty() => ".".to_string(),
                Some(dir) => crate::runtime::io_env::stringify_path(dir),
            },
        };
        let path = self.make_io_path_instance(&target);
        Ok(match path.view() {
            ValueView::Instance { attributes, .. } => {
                let mut attrs = attributes.as_map().clone();
                attrs.insert("cwd".to_string(), Value::str(cwd));
                Value::make_instance(crate::sym!("IO::Path"), attrs)
            }
            _ => path,
        })
    }

    /// `IO::Path.link($name)`: create a hard link named `$name` pointing to
    /// the receiver (the target). Fails with `X::IO::Link`.
    // Cost: O(p + n) plus one link(2), p, n = path lengths.
    pub(crate) fn io_path_link(
        &self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let (_, path_buf) = self.io_path_resolved(attributes);
        let link_name = args.first().map(|v| v.to_string_value()).ok_or_else(|| {
            RuntimeError::new("Too few positionals passed; expected 2 arguments but got 1")
        })?;
        Ok(self.hard_link_op(&path_buf, &link_name))
    }
}

/// The owner a `chown` sets: each id `None` stays as it is.
#[derive(Clone, Copy)]
pub(crate) struct ChownIds {
    uid: Option<i64>,
    gid: Option<i64>,
}
