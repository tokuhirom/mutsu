//! `IO::Spec::*`'s path primitives (predicates, constants, concatenation and relativizing), one function per method, shared by the
//! method table's rows (ADR-11276 §9.19). A function reads its receiver's class as
//! a [`SpecKind`], so `IO::Spec::Win32.join` and `IO::Spec::Unix.join` are one
//! implementation.

use super::io_spec_kind::SpecKind;
use super::io_spec_lexical;
use super::*;

/// The string of argument `i`, empty when the call has none.
// Cost: O(n), n = chars of the argument.
pub(super) fn str_arg(args: &[Value], i: usize) -> String {
    args.get(i).map(Value::to_string_value).unwrap_or_default()
}

/// The directory a relative base starts at.
// Cost: O(n), n = chars of the directory, plus one system call.
pub(super) fn process_cwd() -> String {
    std::env::current_dir()
        .map(|p| p.to_string_lossy().to_string())
        .unwrap_or_else(|_| ".".to_string())
}

impl Interpreter {

    /// `IO::Spec::*.is-absolute($path)`: whether the path is absolute under the class's rules.
    // Cost: O(p), p = chars of the path.
    pub(crate) fn io_spec_is_absolute(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        Ok(Value::truth(io_spec_lexical::is_absolute(kind, &str_arg(args, 0))))
    }

    /// `IO::Spec::*.dir-sep`: the directory separator.
    // Cost: O(1).
    pub(crate) fn io_spec_dir_sep(kind: SpecKind) -> Result<Value, RuntimeError> {
        let is_win32 = kind == SpecKind::Win32;
        Ok(Value::str_from(if is_win32 { "\\" } else { "/" }))
    }

    /// `IO::Spec::*.devnull`: the null device.
    // Cost: O(1).
    pub(crate) fn io_spec_devnull(kind: SpecKind) -> Result<Value, RuntimeError> {
        let is_win32 = kind == SpecKind::Win32;
        Ok(Value::str_from(if is_win32 { "nul" } else { "/dev/null" }))
    }

    /// `IO::Spec::*.rootdir`: the root directory.
    // Cost: O(1).
    pub(crate) fn io_spec_rootdir(kind: SpecKind) -> Result<Value, RuntimeError> {
        let is_win32 = kind == SpecKind::Win32;
        Ok(Value::str_from(if is_win32 { "\\" } else { "/" }))
    }

    /// `IO::Spec::*.catdir(*@parts)`: the directory path made of the parts.
    // Cost: O(n), n = total chars of the parts.
    pub(crate) fn io_spec_catdir(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        // `*@parts` is slurpy: a passed list (`$*SPEC.catdir(<a b>)`) flattens
        // into its elements.
        let mut flat = Vec::new();
        crate::runtime::types::flatten_into_slurpy(args, &mut flat);
        let parts: Vec<String> = flat.iter().map(|a| a.to_string_value()).collect();
        let parts: Vec<&str> = parts.iter().map(String::as_str).collect();
        Ok(Value::str(io_spec_lexical::catdir(kind, &parts)))
    }

    /// `IO::Spec::*.catfile(*@parts)`: the file path made of the parts.
    // Cost: O(n), n = total chars of the parts.
    pub(crate) fn io_spec_catfile(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        Self::io_spec_catdir(kind, args)
    }

    /// `IO::Spec::*.curupdir`: a real `Block` that rejects `.` and `..`, as
    /// Rakudo's `-> str $dir { $dir ne '.' && $dir ne '..' }`. The source is
    /// parsed once; each call builds a fresh closure from it.
    // Cost: O(1) after the first call (one closure creation).
    pub(crate) fn io_spec_curupdir(&mut self) -> Result<Value, RuntimeError> {
        use std::sync::OnceLock;
        static BODY: OnceLock<Vec<crate::ast::Stmt>> = OnceLock::new();
        if BODY.get().is_none() {
            let (stmts, _) =
                crate::parser::parse_program("-> str $dir { $dir ne '.' && $dir ne '..' }")?;
            let _ = BODY.set(stmts);
        }
        let stmts = BODY.get().expect("curupdir source parsed above");
        self.eval_block_value(stmts)
    }

    /// `IO::Spec::*.abs2rel($path, $base)`: the path relative to the base (the current directory by default).
    // Cost: O(n), n = path and base length.
    pub(crate) fn io_spec_abs2rel(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        let cwd = process_cwd();
        let base = args.get(1).map(Value::to_string_value);
        let base = base.as_deref().unwrap_or(&cwd);
        Ok(Value::str(io_spec_lexical::abs2rel(kind, &str_arg(args, 0), base, &cwd)))
    }

    /// `IO::Spec::*.rel2abs($path, $base)`: the path made absolute against the base (the current directory by default).
    // Cost: O(n), n = path, base and cwd length.
    pub(crate) fn io_spec_rel2abs(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        let cwd = process_cwd();
        let base = args.get(1).map(Value::to_string_value);
        let base = base.as_deref().unwrap_or(&cwd);
        Ok(Value::str(io_spec_lexical::rel2abs(kind, &str_arg(args, 0), base, &cwd)))
    }

    /// `IO::Spec::*.basename($path)`: the last segment of the path.
    // Cost: O(n), n = path length.
    pub(crate) fn io_spec_basename(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        let is_win32 = kind == SpecKind::Win32;
        let path = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        let result = if is_win32 {
            if let Some(pos) = path.rfind(['/', '\\']) {
                &path[pos + 1..]
            } else {
                path.as_str()
            }
        } else if let Some(pos) = path.rfind('/') {
            &path[pos + 1..]
        } else {
            path.as_str()
        };
        Ok(Value::str(result.to_string()))
    }

    /// `IO::Spec::*.extension($path)`: everything after the last `.` of the path.
    // Cost: O(n), n = path length.
    pub(crate) fn io_spec_extension(_kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        let path = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        // Extension is everything after the last '.' in the full path
        let result = if let Some(pos) = path.rfind('.') {
            &path[pos + 1..]
        } else {
            ""
        };
        Ok(Value::str(result.to_string()))
    }

    /// `IO::Spec::*.path`: the directories of `%*ENV<PATH>` (`Path` as well on
    /// Win32, whose entries are split on `;` and unquoted, with `.` first).
    // Cost: O(n), n = chars of the variable.
    pub(crate) fn io_spec_path(&self, kind: SpecKind) -> Value {
        if kind == SpecKind::Win32 {
            let path_env = self
                .env_hash_var("PATH")
                .or_else(|| self.env_hash_var("Path"));
            return Value::seq(Self::win32_path_from_env(path_env));
        }
        let path_env = self.env_hash_var("PATH").unwrap_or_default();
        if path_env.is_empty() {
            return Value::seq(Vec::new());
        }
        let parts: Vec<Value> = path_env
            .split(':')
            .map(|p| {
                if p.is_empty() {
                    Value::str_from(".")
                } else {
                    Value::str(p.to_string())
                }
            })
            .collect();
        Value::seq(parts)
    }

    /// `IO::Spec::*.tmpdir`: the temporary directory, as an `IO::Path`.
    // Cost: O(1).
    pub(crate) fn io_spec_tmpdir(&self) -> Value {
        #[cfg(not(target_arch = "wasm32"))]
        let tmpdir_str = std::env::temp_dir().to_string_lossy().to_string();
        #[cfg(target_arch = "wasm32")]
        let tmpdir_str = "/tmp".to_string();
        self.make_io_path_instance(&tmpdir_str)
    }

    /// Win32 `.path` method: takes `%*ENV<PATH>` (or `%*ENV<Path>`), splits
    /// on `;`, strips `"` characters from each entry, always prepends ".".
    fn win32_path_from_env(path_env: Option<String>) -> Vec<Value> {
        let mut result = vec![Value::str_from(".")];
        let raw = match path_env {
            None => return result, // env unset -> (".",)
            Some(v) => v,
        };
        if raw.is_empty() {
            return result; // empty -> (".",)
        }
        // Win32 PATH parsing: split on `;`, strip `"` chars, skip empties.
        for entry in raw.split(';') {
            let cleaned: String = entry.chars().filter(|&c| c != '"').collect();
            if !cleaned.is_empty() {
                result.push(Value::str(cleaned));
            }
        }
        result
    }
}
