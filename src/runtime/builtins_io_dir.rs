//! Directory navigation (`chdir`/`indir`/`tmpdir`/`homedir`) and link (`link`/`symlink`) builtins.
use super::builtins_io::{
    check_null_in_path, has_required_mode_bits, io_exception_failure, parse_io_requirements,
};
use super::*;

impl Interpreter {
    pub(super) fn builtin_chdir(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let (require_dir, require_read, require_write, require_exec) = parse_io_requirements(args);
        // `chdir` accepts its path either before or after the adverbs
        // (`chdir :!d, $path` and `chdir $path, :!d` both name $path), so a
        // `Pair` argument (an adverb) must never be mistaken for the
        // positional path. Mirrors `builtin_indir` below.
        let effective_arg = args
            .iter()
            .find(|arg| !matches!(arg.view(), ValueView::Pair(_, _)))
            .ok_or_else(|| RuntimeError::new("chdir requires a path"))?;
        let effective_arg = if let ValueView::Capture { positional, named } = effective_arg.view() {
            if named.is_empty() && positional.len() == 1 {
                positional[0].clone()
            } else {
                effective_arg.clone()
            }
        } else {
            effective_arg.clone()
        };
        let mut requested = effective_arg.to_string_value();
        let mut requested_cwd_opt: Option<String> = None;
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = effective_arg.view()
            && (class_name == crate::sym!("IO::Path")
                || self
                    .types.class_mro(class_name.as_str())
                    .iter()
                    .any(|n| *n == crate::sym!("IO::Path")))
        {
            requested = attributes
                .as_map()
                .get(crate::sym!("path"))
                .map(|v| v.to_string_value())
                .unwrap_or_default();
            requested_cwd_opt = attributes.as_map().get(crate::sym!("cwd")).map(|v| v.to_string_value());
        }
        check_null_in_path(&requested)?;
        let path_buf = if Path::new(&requested).is_absolute() {
            self.resolve_path(&requested)
        } else if let Some(cwd) = &requested_cwd_opt {
            self.io.apply_chroot(PathBuf::from(cwd).join(Path::new(&requested)))
        } else {
            self.resolve_path(&requested)
        };
        let absolute_target = if path_buf.is_absolute() {
            path_buf
        } else {
            self.resolve_path(&crate::runtime::io_env::stringify_path(&path_buf))
        };
        // The `:d` adverb (default `True`) is what requests the directory
        // test, and existence is part of that test: `chdir :!d, $path` must
        // succeed against a path that need not exist at all, because
        // `$*CWD` is a *virtual* working directory, not a real process one
        // (verified against rakudo: even a `chdir` to a real, existing
        // directory never issues an OS-level `chdir(2)` — `/proc/self/cwd`
        // is unchanged afterwards, only `$*CWD` and subprocess-spawn `:cwd`
        // move). See `builtin_indir` for the identical reasoning.
        let skip_existence_test = !require_dir;
        if !skip_existence_test && !absolute_target.exists() {
            return Ok(io_exception_failure(
                "X::IO::Chdir",
                format!(
                    "Failed to change the working directory to '{}': does not exist",
                    absolute_target.display()
                ),
            ));
        }
        if require_dir && !absolute_target.is_dir() {
            return Ok(io_exception_failure(
                "X::IO::Chdir",
                format!(
                    "Failed to change the working directory to '{}': is not a directory",
                    absolute_target.display()
                ),
            ));
        }
        if !has_required_mode_bits(&absolute_target, require_read, require_write, require_exec) {
            return Ok(io_exception_failure(
                "X::IO::Chdir",
                format!(
                    "Failed to change the working directory to '{}': permission denied",
                    absolute_target.display()
                ),
            ));
        }
        let canonical = fs::canonicalize(&absolute_target).unwrap_or(absolute_target);
        // Raku's chdir primarily updates $*CWD. We attempt the OS-level
        // chdir for directories but do not treat failure as fatal — the
        // real validation comes from the :d/:r/:w/:x test adverbs above.
        if canonical.is_dir() {
            let _ = std::env::set_current_dir(&canonical);
        }
        let cwd_val = self.make_io_path_instance(&crate::runtime::io_env::stringify_path(&canonical));
        self.env.insert("$*CWD".to_string(), cwd_val.clone());
        self.env.insert("*CWD".to_string(), cwd_val.clone());
        // Carry the write across the return of every enclosing routine, as
        // an assignment to `$*CWD` does (`record_foreign_dynamic_write`).
        self.record_runtime_name_write("$*CWD");
        self.record_runtime_name_write("*CWD");
        Ok(cwd_val)
    }

    pub(super) fn builtin_indir(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let (require_dir, require_read, require_write, require_exec) = parse_io_requirements(args);
        let mut path_arg: Option<Value> = None;
        let mut body_arg: Option<Value> = None;
        for arg in args {
            if matches!(arg.view(), ValueView::Pair(_, _)) {
                continue;
            }
            if path_arg.is_none() {
                path_arg = Some(arg.clone());
            } else {
                body_arg = Some(arg.clone());
            }
        }
        let path_arg = path_arg.ok_or_else(|| RuntimeError::new("indir requires a path"))?;
        // The `:d` adverb (default `True`) is what asks for the directory
        // test, and existence is part of that test: `indir :!d, $path, {...}`
        // runs its block against a path that need not exist at all, because
        // `$*CWD` is a *virtual* working directory rather than a process
        // chdir. Testing existence unconditionally (`skip_existence_test`
        // false below) made every `:!d` call return a Failure instead —
        // invisible until `[+]` stopped silently numifying an unhandled
        // Failure to `0` (roast S32-io/indir.t reduces exactly such a list).
        let skip_existence_test = !require_dir;
        let mut requested = path_arg.to_string_value();
        let mut requested_cwd_opt: Option<String> = None;
        if let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = path_arg.view()
            && class_name == crate::sym!("IO::Path")
        {
            requested = attributes
                .as_map()
                .get(crate::sym!("path"))
                .map(|v| v.to_string_value())
                .unwrap_or_default();
            requested_cwd_opt = attributes.as_map().get(crate::sym!("cwd")).map(|v| v.to_string_value());
        }
        check_null_in_path(&requested)?;
        let path_buf = if Path::new(&requested).is_absolute() {
            self.resolve_path(&requested)
        } else if let Some(cwd) = &requested_cwd_opt {
            self.io.apply_chroot(PathBuf::from(cwd).join(Path::new(&requested)))
        } else {
            self.resolve_path(&requested)
        };
        let absolute_target = if path_buf.is_absolute() {
            path_buf
        } else {
            self.resolve_path(&crate::runtime::io_env::stringify_path(&path_buf))
        };
        if !skip_existence_test && !absolute_target.exists() {
            return Ok(io_exception_failure(
                "X::IO::Chdir",
                format!(
                    "Failed to change the working directory to '{}': does not exist",
                    absolute_target.display()
                ),
            ));
        }
        if require_dir && !absolute_target.is_dir() {
            return Ok(io_exception_failure(
                "X::IO::Chdir",
                format!(
                    "Failed to change the working directory to '{}': is not a directory",
                    absolute_target.display()
                ),
            ));
        }
        if !has_required_mode_bits(&absolute_target, require_read, require_write, require_exec) {
            return Ok(io_exception_failure(
                "X::IO::Chdir",
                format!(
                    "Failed to change the working directory to '{}': permission denied",
                    absolute_target.display()
                ),
            ));
        }
        let saved = self.env.get("$*CWD").cloned();
        let canonical = fs::canonicalize(&absolute_target).unwrap_or(absolute_target);
        let cwd_val = self.make_io_path_instance(&crate::runtime::io_env::stringify_path(&canonical));
        self.env.insert("$*CWD".to_string(), cwd_val.clone());
        self.env.insert("*CWD".to_string(), cwd_val);
        let result = if let Some(body) = body_arg {
            if matches!(
                body.view(),
                ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
            ) {
                self.call_sub_value(body, vec![])
            } else {
                Ok(body)
            }
        } else {
            Ok(Value::NIL)
        };
        if let Some(prev) = saved {
            self.env.insert("$*CWD".to_string(), prev.clone());
            self.env.insert("*CWD".to_string(), prev);
        } else {
            self.env.remove("$*CWD");
            self.env.remove("*CWD");
        }
        result
    }

    pub(super) fn builtin_tmpdir(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(path_value) = args.first() {
            let path = path_value.to_string_value();
            let path_buf = self.resolve_path(&path);
            if !path_buf.is_dir() {
                return Err(RuntimeError::new("tmpdir path must be a directory"));
            }
            let repr = crate::runtime::io_env::stringify_path(&path_buf);
            let val = self.make_io_path_instance(&repr);
            self.env.insert("$*TMPDIR".to_string(), val.clone());
            return Ok(val);
        }
        Ok(self
            .env
            .get("$*TMPDIR")
            .map(Value::deref_container)
            .unwrap_or_else(|| Value::str(String::new())))
    }

    pub(super) fn builtin_homedir(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        if let Some(path_value) = args.first() {
            let path = path_value.to_string_value();
            let path_buf = self.resolve_path(&path);
            if !path_buf.is_dir() {
                return Err(RuntimeError::new("homedir path must be a directory"));
            }
            let repr = crate::runtime::io_env::stringify_path(&path_buf);
            let home_val = self.make_io_path_instance(&repr);
            self.env.insert("$*HOME".to_string(), home_val);
            return Ok(self.make_io_path_instance(&repr));
        }
        Ok(Value::str(
            self.get_dynamic_string("$*HOME").unwrap_or_default(),
        ))
    }

    // Cost: O(|target| + |link|) plus one `link(2)`.
    pub(super) fn builtin_link(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let target = args
            .first()
            .map(|v| v.to_string_value())
            .ok_or_else(|| RuntimeError::new("link requires a target"))?;
        let link = args
            .get(1)
            .map(|v| v.to_string_value())
            .ok_or_else(|| RuntimeError::new("link requires a link name"))?;
        // Creates a new hard link `$link` pointing at `$target`. On failure
        // (target missing, link already exists, ...) Raku returns a Failure
        // carrying X::IO::Link rather than throwing immediately.
        Ok(self.hard_link_op(&self.resolve_path(&target), &link))
    }

    /// `link` and `IO::Path.link`: make `link` (as written; resolved against
    /// the cwd here) a hard link to the already-resolved `target`. Returns
    /// `True`, or a `Failure` carrying `X::IO::Link`.
    // Cost: O(|target| + |link|) plus one `link(2)`.
    pub(super) fn hard_link_op(&self, target: &std::path::Path, link: &str) -> Value {
        let link_buf = self.resolve_path(link);
        match crate::runtime::native_io::fs_syscalls::hard_link(target, &link_buf) {
            Ok(()) => Value::TRUE,
            Err(reason) => link_failure("X::IO::Link", "link", target, &link_buf, &reason),
        }
    }

    // Cost: O(|target| + |link|) plus one `symlink(2)`.
    pub(super) fn builtin_symlink(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Platforms with no symlink syscall refuse before touching the args, so
        // the rest of the body compiles only where it can run.
        #[cfg(not(any(unix, windows)))]
        {
            let _ = args;
            Err(RuntimeError::new("symlink not supported on this platform"))
        }
        #[cfg(any(unix, windows))]
        {
            let target = args
                .first()
                .map(|v| v.to_string_value())
                .ok_or_else(|| RuntimeError::new("symlink requires a target"))?;
            let link = args
                .get(1)
                .map(|v| v.to_string_value())
                .ok_or_else(|| RuntimeError::new("symlink requires a link name"))?;
            // The link names the target's absolute path unless `:!absolute` asks
            // for the path as written.
            let resolved = self.resolve_path(&target);
            let absolute = crate::runtime::call_helpers::named_value(args, "absolute")
                .is_none_or(|v| v.truthy());
            let contents = if absolute {
                resolved.clone()
            } else {
                std::path::PathBuf::from(&target)
            };
            Ok(self.symlink_op(&resolved, &contents, &link))
        }
    }

    /// `symlink` and `IO::Path.symlink`: make `link` (as written; resolved
    /// against the cwd here) a symbolic link whose contents are `target_os`;
    /// `target` is the resolved target the failure message names. Returns
    /// `True`, or a `Failure` carrying `X::IO::Symlink`.
    // Cost: O(|target| + |link|) plus one `symlink(2)`.
    #[cfg(any(unix, windows))]
    pub(super) fn symlink_op(
        &self,
        target: &std::path::Path,
        target_os: &std::path::Path,
        link: &str,
    ) -> Value {
        let link_buf = self.resolve_path(link);
        #[cfg(unix)]
        let result = crate::runtime::native_io::fs_syscalls::symlink(target_os, &link_buf);
        #[cfg(windows)]
        let result = {
            let metadata = fs::metadata(target_os);
            if metadata.map(|meta| meta.is_dir()).unwrap_or(false) {
                windows_fs::symlink_dir(target_os, &link_buf)
            } else {
                windows_fs::symlink_file(target_os, &link_buf)
            }
            .map_err(|err| {
                format!(
                    "Failed to symlink file: {}",
                    crate::runtime::native_io::fs_errors::libuv_text(&err)
                )
            })
        };
        match result {
            Ok(()) => Value::TRUE,
            Err(reason) => {
                link_failure("X::IO::Symlink", "symlink", target, &link_buf, &reason)
            }
        }
    }

}

/// The `Failure` a failed `link` / `symlink` returns, worded as Rakudo's
/// `X::IO::Link` / `X::IO::Symlink`: both paths absolute, and `reason` the
/// libuv-worded `os-error` (`fs_syscalls`).
// Cost: O(|target| + |link| + |reason|).
fn link_failure(
    class_name: &str,
    noun: &str,
    target: &std::path::Path,
    link: &std::path::Path,
    reason: &str,
) -> Value {
    use crate::symbol::Symbol;
    let absolute = |p: &std::path::Path| crate::runtime::native_io::io_spec_lexical::canonpath(crate::runtime::native_io::io_spec_kind::SpecKind::platform(), &crate::runtime::io_env::stringify_path(p), false);
    let target = absolute(target);
    let link = absolute(link);
    let msg = format!("Failed to create {noun} called '{link}' on target '{target}': {reason}");
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(msg));
    attrs.insert("target".to_string(), Value::str(target));
    attrs.insert("name".to_string(), Value::str(link));
    attrs.insert("os-error".to_string(), Value::str(reason.to_string()));
    crate::runtime::native_io::fs_errors::failure_of(Value::make_instance(
        Symbol::intern(class_name),
        attrs,
    ))
}
