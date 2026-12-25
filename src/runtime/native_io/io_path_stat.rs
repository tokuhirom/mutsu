use super::io_spec_lexical;
use super::*;
use crate::value::AttrMap;

impl Interpreter {
    /// `IO::Path.absolute`: the path made absolute against `$base` (the
    /// instance's `CWD` by default, which is `$*CWD` unless it was given one),
    /// as the receiver's SPEC writes it. Depends on the cwd, which the
    /// interpreter owns, and not on the filesystem.
    // Cost: O(p), p = chars of the path.
    pub(crate) fn io_path_absolute(
        &self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let base = crate::runtime::call_helpers::positional_value(args, 0);
        Ok(Value::str(self.io_path_absolute_str(attributes, base)))
    }

    // Cost: O(p), p = chars of the path.
    pub(crate) fn io_path_absolute_str(&self, attributes: &AttrMap, base: Option<&Value>) -> String {
        let kind = Self::io_path_spec_kind(attributes);
        let p = attributes
            .get("path")
            .map(Value::to_string_value)
            .unwrap_or_default();
        let cwd = crate::runtime::io_env::stringify_path(&self.get_cwd_path());
        // An absolute path has no use for `$base`, but on Win32 it may lack the
        // volume, which is its own `CWD`'s.
        let base = base
            .filter(|_| !io_spec_lexical::is_absolute(kind, &p))
            .or_else(|| attributes.get("cwd"))
            .map_or_else(|| cwd.clone(), Value::to_string_value);
        io_spec_lexical::rel2abs(kind, &p, &base, &cwd)
    }

    /// `IO::Path.relative`: the path relative to `$base` (`$*CWD` by default),
    /// as the receiver's SPEC writes it. Depends on the cwd, which the
    /// interpreter owns, and not on the filesystem.
    // Cost: O(p + b), p = chars of the path, b = chars of the base.
    pub(crate) fn io_path_relative(
        &self,
        attributes: &AttrMap,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        let cwd = crate::runtime::io_env::stringify_path(&self.get_cwd_path());
        let base = crate::runtime::call_helpers::positional_value(args, 0)
            .map_or_else(|| cwd.clone(), Value::to_string_value);
        Ok(Value::str(io_spec_lexical::abs2rel(
            Self::io_path_spec_kind(attributes),
            &self.io_path_absolute_str(attributes, None),
            &base,
            &cwd,
        )))
    }

    /// `IO::Path.CWD`: the directory the path was made relative to, the
    /// instance's own `cwd` attribute or else the current working directory.
    // Cost: O(1).
    pub(crate) fn io_path_cwd_of(&self, attributes: &AttrMap) -> String {
        attributes
            .get("cwd")
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| crate::runtime::io_env::stringify_path(&self.get_cwd_path()))
    }

    /// `IO::Path.raku`: the `.new` call that rebuilds the path, with its `:CWD`.
    /// It renders the instance's `:SPEC` explicitly unless the class implies
    /// it (a SPEC-variant class such as `IO::Path::Win32`, or a subclass of
    /// one), matching Rakudo. The instance's actual
    /// class names the call, not one derived from the `SPEC` attribute, so
    /// `is-deeply $p.raku.EVAL, $p` round-trips (the class is part of an
    /// instance's equality).
    // Cost: O(p + m), p = chars of the path, m = length of the class's MRO.
    pub(crate) fn io_path_raku(&self, class_name: &str, attributes: &AttrMap) -> String {
        let p = attributes
            .get("path")
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        // The type shows as `.^name` does (a mixin is `IO::Path+{R}`).
        let display = crate::value::user_facing_type_name(class_name);
        // Rakudo omits `:SPEC` only when the class implies it: a SPEC-variant
        // class (`IO::Path::Win32`) or a subclass of one. Any other class, a
        // user subclass of `IO::Path` included, shows the instance's own SPEC.
        let implies_spec = Self::is_io_path_spec_variant(&display)
            || self
                .types.class_mro(class_name)
                .iter()
                .any(|c| Self::is_io_path_spec_variant(c.as_str()));
        let spec = if implies_spec {
            String::new()
        } else {
            format!(":SPEC({}), ", io_path_spec_name(attributes))
        };
        format!(
            "{}.new({}, {}:CWD({}))",
            display,
            crate::builtins::methods_0arg::raku_repr::escape_raku_str(&p),
            spec,
            crate::builtins::methods_0arg::raku_repr::escape_raku_str(&self.io_path_cwd_of(attributes))
        )
    }

    /// Whether `name` is one of the `IO::Path` subclasses whose class implies
    /// its SPEC (`IO::Path::Unix`, `::Win32`, `::Cygwin`, `::QNX`).
    // Cost: O(1).
    pub(crate) fn is_io_path_spec_variant(name: &str) -> bool {
        matches!(
            name,
            "IO::Path::Unix" | "IO::Path::Win32" | "IO::Path::Cygwin" | "IO::Path::QNX"
        )
    }



    /// The answer of one `stat`-only `IO::Path` method: the `e`/`f`/`d`/`l`/
    /// `r`/`w`/`x`/`rw`/`rwx`/`z` file tests and the `mode`/`inode`/`dev`/
    /// `devtype`/`s`/`created`/`modified`/`accessed`/`changed` readers, named by
    /// `kind` (the method's own name; the `-e $path` file-test operators share
    /// [`io_file_test`]). The receiver's path is
    /// resolved against the cwd and the filesystem is read via `stat` only: no
    /// `io_handles` allocation, no output, no content read. A missing path is a
    /// `Failure`, as in Rakudo.
    // Cost: O(p) plus one filesystem query, p = path length.
    pub(crate) fn io_path_stat(&self, attributes: &AttrMap, kind: &str) -> Result<Value, RuntimeError> {
        let p = attributes
            .get("path")
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        let path_buf = self.resolve_io_path_buf(attributes, &p);
        io_path_stat_result(&path_buf, kind)
    }

    /// Resolve an `IO::Path`'s `path` attribute to an absolute filesystem
    /// `PathBuf` against the VM-owned cwd (`$*CWD` / the instance `cwd` attribute /
    /// the process cwd), applying any chroot. Purely lexical (no filesystem
    /// access) — shared by the `&self` native IO::Path methods
    /// (`io_path_stat` / `io_path_content_read`) and `native_io_path`.
    pub(crate) fn resolve_io_path_buf(&self, attributes: &AttrMap, p: &str) -> PathBuf {
        let instance_cwd = attributes.get("cwd").map(|v| v.to_string_value());
        if Path::new(p).is_absolute() {
            self.resolve_path(p)
        } else if let Some(cwd) = &instance_cwd
            && Path::new(cwd).is_relative()
            && Path::new(cwd) != self.get_cwd_path()
        {
            // A relative `CWD` (`"dir/link".IO.readlink`) starts at `$*CWD`,
            // unless it is a relative `$*CWD` itself, which starts where the
            // process does.
            let joined = PathBuf::from(cwd).join(Path::new(p));
            self.resolve_path(&crate::runtime::io_env::stringify_path(&joined))
        } else if let Some(cwd) = &instance_cwd {
            self.io.apply_chroot(PathBuf::from(cwd).join(Path::new(p)))
        } else {
            self.resolve_path(p)
        }
    }

}

/// The type name of an `IO::Path`'s `SPEC` attribute, `IO::Spec::Unix`
/// when it has none (the POSIX default).
// Cost: O(1).
fn io_path_spec_name(attributes: &AttrMap) -> String {
    match attributes.get("SPEC").map(|v| v.view()) {
        Some(ValueView::Package(n)) => n.resolve().to_string(),
        Some(ValueView::Instance { class_name, .. }) => class_name.resolve().to_string(),
        _ => "IO::Spec::Unix".to_string(),
    }
}

/// Pure `stat`-based result for the [`crate::runtime::Interpreter::io_path_stat`] methods given an
/// already-resolved `path_buf`, which also names the path in a Failure's
/// message. Factored out so both the VM-native path and `native_io_path`
/// run the exact same filesystem queries and Failure shaping.
fn io_path_stat_result(path_buf: &Path, method: &str) -> Result<Value, RuntimeError> {
    // A missing path is reported by its absolute form, as Rakudo's
    // `X::IO::DoesNotExist` does (`fs_errors` module docs).
    let abs = path_buf.to_string_lossy();
    let p = abs.as_ref();
    match method {
        "e" => Ok(Value::truth(path_buf.exists())),
        "f" | "d" | "l" | "r" | "w" | "x" | "rw" | "rwx" => {
            match super::helpers::io_file_test(path_buf, method) {
                Some(answer) => Ok(Value::truth(answer)),
                None => Ok(io_path_missing_failure(p, method)),
            }
        }
        "z" => match fs::metadata(path_buf) {
            Ok(meta) => Ok(Value::truth(meta.len() == 0)),
            Err(_) => Ok(io_path_missing_failure(p, "z")),
        },
        // `.mode` returns an `IntStr` allomorph (`.Int` = the octal mode value,
        // `.Str` = the zero-padded octal string) and fails with
        // `X::IO::DoesNotExist` on a missing path (roast S32-io/file-tests.t).
        "mode" => match fs::metadata(path_buf) {
            Ok(metadata) => {
                #[cfg(unix)]
                let (mode, s) = {
                    let m = metadata.permissions().mode() & 0o777;
                    (m as i64, format!("{:04o}", m))
                };
                #[cfg(not(unix))]
                let (mode, s) = if metadata.permissions().readonly() {
                    (0o444, "0444".to_string())
                } else {
                    (0o666, "0666".to_string())
                };
                crate::runtime::methods_object_native_ctors_misc::build_native_allomorph_value("IntStr", &[Value::int(mode), Value::str(s)])
            }
            Err(_) => Ok(io_path_missing_failure(p, "mode")),
        },
        "inode" | "dev" | "devtype" | "user" | "group" => match fs::metadata(path_buf) {
            Ok(meta) => {
                #[cfg(unix)]
                {
                    use std::os::unix::fs::MetadataExt;
                    let number = match method {
                        "inode" => meta.ino(),
                        "dev" => meta.dev(),
                        "user" => meta.uid().into(),
                        "group" => meta.gid().into(),
                        _ => meta.rdev(),
                    };
                    Ok(i64::try_from(number)
                        .map(Value::int)
                        .unwrap_or_else(|_| Value::bigint(number.into())))
                }
                #[cfg(not(unix))]
                {
                    let _ = meta;
                    Ok(Value::NIL)
                }
            }
            Err(_) => Ok(io_path_missing_failure(p, method)),
        },
        "s" => match fs::metadata(path_buf) {
            Ok(meta) => Ok(Value::int(meta.len() as i64)),
            // `.s` on a missing path fails with `X::IO::DoesNotExist` (a Failure),
            // not a thrown generic error (roast S32-io/file-tests.t).
            Err(_) => Ok(io_path_missing_failure(p, "s")),
        },
        // `.created`/`.modified`/`.accessed`/`.changed` return an `Instant` in
        // Raku, and fail with `X::IO::DoesNotExist` (a Failure) on a missing
        // path — not a plain Int / generic error (roast S32-io/file-tests.t).
        "created" | "accessed" | "modified" | "changed" => {
            let code = match method {
                "created" => 5,
                "accessed" => 6,
                "modified" => 7,
                _ => 8,
            };
            match crate::runtime::nqp_stat::stat_time(path_buf, code, false) {
                Ok(t) => Ok(Value::make_instant_from_posix(t)),
                Err(_) => Ok(io_path_missing_failure(p, method)),
            }
        }
        _ => unreachable!("io_path_stat_result called with non-stat method"),
    }
}
