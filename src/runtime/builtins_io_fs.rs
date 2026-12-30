//! Filesystem builtins: `dir`, `copy`, `rename`, `chmod`, `chown`, `mkdir`, `rmdir`.
use super::builtins_io::{check_null_in_path, io_exception_error};
use super::*;
use crate::value::ValueView;

impl Interpreter {
    pub(super) fn builtin_dir(&mut self, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut requested_opt: Option<String> = None;
        let mut requested_cwd_opt: Option<String> = None;
        let mut test_opt: Option<Value> = None;
        for arg in args {
            if let ValueView::Pair(key, val) = arg.view()
                && key == "test"
            {
                test_opt = Some(val.clone());
                continue;
            }
            if requested_opt.is_none() {
                if let ValueView::Instance {
                    class_name,
                    attributes,
                    ..
                } = arg.view()
                    && class_name == crate::sym!("IO::Path")
                {
                    requested_opt = Some(
                        attributes
                            .as_map()
                            .get(crate::sym!("path"))
                            .map(|v| v.to_string_value())
                            .unwrap_or_default(),
                    );
                    requested_cwd_opt = attributes.as_map().get(crate::sym!("cwd")).map(|v| v.to_string_value());
                } else {
                    requested_opt = Some(arg.to_string_value());
                }
            }
        }
        self.dir_listing(
            requested_opt,
            requested_cwd_opt,
            test_opt,
            crate::sym!("IO::Path"),
        )
    }

    /// The one body of `dir` and `IO::Path.dir` (rakudo's `sub dir` is
    /// `$path.IO.dir(|c)`): list `requested` (default `$*CWD`) as a `Seq` of
    /// `class` paths, filtered by `test` (default: everything except `.` and
    /// `..`). A directory that cannot be read throws `X::IO::Dir` with rakudo's
    /// message.
    // Cost: O(n), n = directory entries (plus the `test` smartmatch per entry).
    pub(crate) fn dir_listing(
        &mut self,
        requested_opt: Option<String>,
        requested_cwd_opt: Option<String>,
        test_opt: Option<Value>,
        class: Symbol,
    ) -> Result<Value, RuntimeError> {
        let dir_from_cwd = requested_opt.is_none();
        let requested = requested_opt.unwrap_or_else(|| {
            self.get_dynamic_string("$*CWD")
                .unwrap_or_else(|| ".".to_string())
        });
        let path_buf = if Path::new(&requested).is_absolute() {
            self.resolve_path(&requested)
        } else if let Some(cwd) = &requested_cwd_opt {
            self.resolve_path_from(Path::new(cwd), &requested)
        } else {
            self.resolve_path(&requested)
        };
        let requested_path = PathBuf::from(&requested);
        let requested_is_absolute = requested_path.is_absolute();
        let mut entries = Vec::new();
        // A `:test` runs in the listed path's own `CWD` when it carries one,
        // else in the caller's `$*CWD` (rakudo's `IO::Path.dir`), never in the
        // listed directory itself. Built once per listing, not per entry: a
        // `dir(:test(rx))` over a system library directory has thousands
        // (#18003).
        let cwd_val = requested_cwd_opt
            .as_ref()
            .filter(|_| test_opt.is_some())
            .map(|cwd| self.make_io_path_instance(cwd));
        // A plain regex test that runs no user code cannot observe `$_`,
        // `$*CWD`, its defining scope or the caller's `$/` (rakudo's `ACCEPTS` binds `$/`
        // in `dir`'s own frame), so each entry is only asked whether it
        // matches: no closure scope, topic, capture variables or Match
        // object per entry. Decided once per listing (#18003).
        // (`:test($rx)` passes the variable's container.)
        let quiet_regex = test_opt
            .as_ref()
            .map(Value::deref_container)
            .filter(|test| {
                let single_match = match test.view() {
                    ValueView::Regex(_) => true,
                    // `rx:i/.../` carries its modifiers inline in `pattern`;
                    // the counting and positioning adverbs keep the general
                    // path.
                    ValueView::RegexWithAdverbs(a) => {
                        !(a.global || a.exhaustive || a.overlap || a.pos || a.continue_)
                            && a.repeat.is_none()
                            && a.nth.is_none()
                    }
                    _ => false,
                };
                single_match && Self::regex_literal_facts_of(test).runs_no_user_code
            });
        let mut push_entry = |basename: &str| {
            if let Some(test) = &test_opt {
                let matched = if let Some(rx) = &quiet_regex {
                    self.regex_match_with_captures_value(rx, basename)
                        .is_some()
                } else {
                    self.dir_test_matches(test, basename, cwd_val.as_ref())
                };
                if !matched {
                    return;
                }
            }
            // When dir() is called with no explicit path (using $*CWD) or with ".",
            // return just basenames. Otherwise prefix with the requested path.
            let out_path = if dir_from_cwd || requested == "." {
                PathBuf::from(basename)
            } else if requested_is_absolute && self.io.chroot_root.is_some() {
                path_buf.join(basename)
            } else {
                requested_path.join(basename)
            };
            let mut attrs = HashMap::new();
            attrs.insert(
                "path".to_string(),
                Value::str(crate::runtime::io_env::stringify_path(&out_path)),
            );
            if !out_path.is_absolute() {
                if let Some(cwd) = &requested_cwd_opt {
                    attrs.insert("cwd".to_string(), Value::str(cwd.clone()));
                } else if dir_from_cwd && requested_is_absolute {
                    attrs.insert(
                        "cwd".to_string(),
                        Value::str(crate::runtime::io_env::stringify_path(&path_buf)),
                    );
                }
            }
            entries.push(Value::make_instance(class, attrs));
        };

        if test_opt.is_some() {
            push_entry(".");
            push_entry("..");
        }
        let dir_failure = |err: std::io::Error| {
            // MoarVM's wording: the absolute path, then libuv's lower-case
            // reason without the OS error number.
            let reason = err.to_string();
            let reason = reason.split(" (os error").next().unwrap_or(&reason);
            let mut chars = reason.chars();
            let reason = match chars.next() {
                Some(c) => c.to_lowercase().chain(chars).collect::<String>(),
                None => String::new(),
            };
            io_exception_error(
                "X::IO::Dir",
                format!(
                    "Failed to get the directory contents of '{}': Failed to open dir: {}",
                    crate::runtime::io_env::stringify_path(&path_buf),
                    reason
                ),
            )
        };
        let read = match fs::read_dir(&path_buf) {
            Ok(read) => read,
            Err(err) => return Err(dir_failure(err)),
        };
        for entry in read {
            let entry = match entry {
                Ok(entry) => entry,
                Err(err) => return Err(dir_failure(err)),
            };
            let basename = entry.file_name().to_string_lossy().to_string();
            push_entry(&basename);
        }
        // `dir` returns a `Seq` in Rakudo (`dir.^name eq 'Seq'`), so it
        // flattens as a listop argument (`map { ... }, dir`). A plain `List`
        // would be treated as a single item by the listop map/grep arg path.
        Ok(Value::seq(entries))
    }

    pub(super) fn builtin_copy(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut positional = Vec::new();
        let mut createonly = false;
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "createonly" => {
                    createonly = value.truthy();
                }
                _ => positional.push(arg),
            }
        }
        // `resolve_io_arg_path` reads an IO::Path (or a `%?RESOURCES` entry,
        // which shares its rows) for the file it names, and stringifies
        // anything else.
        let (src_buf, source) = positional
            .first()
            .map(|v| self.resolve_io_arg_path(v))
            .ok_or_else(|| RuntimeError::new("copy requires a source path"))?;
        let (dest_buf, dest) = positional
            .get(1)
            .map(|v| self.resolve_io_arg_path(v))
            .ok_or_else(|| RuntimeError::new("copy requires a destination path"))?;
        check_null_in_path(&source)?;
        check_null_in_path(&dest)?;
        Ok(self.copy_file_op(&src_buf, &dest_buf, createonly))
    }

    pub(super) fn builtin_rename(&self, name: &str, args: &[Value]) -> Result<Value, RuntimeError> {
        let mut positional = Vec::new();
        let mut createonly = false;
        for arg in args {
            match arg.view() {
                ValueView::Pair(key, value) if key == "createonly" => {
                    createonly = value.truthy();
                }
                _ => positional.push(arg),
            }
        }
        let source = positional
            .first()
            .map(|v| v.to_string_value())
            .ok_or_else(|| RuntimeError::new("rename requires a source path"))?;
        let dest = positional
            .get(1)
            .map(|v| v.to_string_value())
            .ok_or_else(|| RuntimeError::new("rename requires a destination path"))?;
        let src_buf = self.resolve_path(&source);
        let dest_buf = self.resolve_path(&dest);
        Ok(self.rename_file_op(name, &src_buf, &dest_buf, createonly))
    }

    pub(super) fn builtin_chmod(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        // Permission bits are a unix concept; the gate is up here rather than
        // inside the per-path loop so the rest of the body compiles only where
        // it can run (wasm32 is not unix).
        #[cfg(not(unix))]
        {
            let _ = args;
            Err(RuntimeError::new("chmod not supported on this platform"))
        }
        #[cfg(unix)]
        {
            let mode_value = args
                .first()
                .cloned()
                .ok_or_else(|| RuntimeError::new("chmod requires a mode"))?;
            let Some(mode_int) = crate::runtime::native_io::fs_ops::chmod_mode(&mode_value) else {
                return Err(RuntimeError::new(format!(
                    "Invalid mode: {}",
                    mode_value.to_string_value()
                )));
            };
            // `chmod 0o755, <a b>` passes a single list argument; flatten so
            // each path is chmod'd individually rather than stringifying the
            // whole list into one bogus path. Per raku's `sub chmod`, a path
            // that fails to chmod is silently dropped from the result rather
            // than throwing.
            let paths: Vec<Value> = args
                .iter()
                .skip(1)
                .flat_map(crate::runtime::utils::value_to_list)
                .collect();
            let mut changed = Vec::new();
            for path_value in &paths {
                let path = path_value.to_string_value();
                let path_buf = self.resolve_path(&path);
                let perms = PermissionsExt::from_mode(mode_int);
                if fs::set_permissions(&path_buf, perms).is_ok() {
                    changed.push(path_value.clone());
                }
            }
            // Like `unlink`, the real `sub chmod` builds its result in an
            // `Array` variable and returns it as-is (an `Array` satisfies
            // its `--> List` constraint without coercion), so it gists with
            // `[...]`, not `(...)`.
            Ok(Value::real_array(changed))
        }
    }

    /// `sub chown(*@filenames, :uid, :gid)`: change the owner of each file;
    /// the result is the files whose owner changed, as rakudo's
    /// `@filenames.grep(*.IO.chown(...))`.
    // Cost: O(f * p) plus one chown(2) per file, f = files, p = path length.
    pub(super) fn builtin_chown(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let (named, positional): (Vec<Value>, Vec<Value>) = args
            .iter()
            .cloned()
            .partition(|arg| matches!(arg.view(), ValueView::Pair(..)));
        let ids = self.chown_ids(&named)?;
        let mut changed = Vec::new();
        for file in positional.iter().flat_map(crate::runtime::utils::value_to_list) {
            let shown = file.to_string_value();
            let path_buf = self.resolve_path(&shown);
            if Self::chown_path(&shown, &path_buf, ids)?.truthy() {
                changed.push(file);
            }
        }
        Ok(Value::seq(changed))
    }

    pub(super) fn builtin_mkdir(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        let path = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| {
                self.get_dynamic_string("$*CWD")
                    .unwrap_or_else(|| ".".to_string())
            });
        let path_buf = self.resolve_path(&path);
        // The sub is `IO::Path.new($path).mkdir($mode)`: it answers the
        // directory's IO::Path, or the Failure the method answers.
        Ok(
            match self.mkdir_op(&path_buf, native_io::fs_ops::mkdir_mode(args.get(1))) {
                Ok(()) => match args.first() {
                    Some(given)
                        if matches!(given.view(), ValueView::Instance { class_name, .. }
                            if class_name == crate::sym!("IO::Path")
                                || class_name.as_str().starts_with("IO::Path::")) =>
                    {
                        given.clone()
                    }
                    _ => self.make_io_path_instance(&path),
                },
                Err(exception) => native_io::fs_errors::failure_of(exception),
            },
        )
    }

    /// `rmdir(*@paths)`: the paths it removed. Like `unlink`, it drops a path
    /// it cannot remove; the method `.rmdir` fails instead.
    // Cost: O(p) system calls, p = paths.
    pub(super) fn builtin_rmdir(&self, args: &[Value]) -> Result<Value, RuntimeError> {
        if args.is_empty() {
            return Err(super::builtins_io::no_zero_arg_error("rmdir()"));
        }
        let removed = args
            .iter()
            .flat_map(crate::runtime::utils::value_to_list)
            .filter(|path| fs::remove_dir(self.resolve_path(&path.to_string_value())).is_ok())
            .collect();
        Ok(Value::real_array(removed))
    }
}
