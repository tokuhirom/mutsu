//! `IO::Spec::*`'s path primitives (splitting and joining), one function per method, shared by the
//! method table's rows (ADR-11276 §9.19). A function reads its receiver's class as
//! a [`SpecKind`], so `IO::Spec::Win32.join` and `IO::Spec::Unix.join` are one
//! implementation.

use super::io_spec_kind::SpecKind;
use super::io_spec_lexical;
use super::io_spec_paths::str_arg;
use super::*;

impl Interpreter {

    /// `IO::Spec::*.splitpath($path, :nofile)`: the volume, directory and file as a list.
    // Cost: O(n), n = path length.
    pub(crate) fn io_spec_splitpath(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        let nofile = args.iter().any(
            |a| matches!(a.view(), ValueView::Pair(k, v) if k == "nofile" && v.truthy()),
        );
        let path = args
            .iter()
            .find(|a| !matches!(a.view(), ValueView::Pair(..)))
            .map(Value::to_string_value)
            .unwrap_or_default();
        let (volume, dir, file) = io_spec_lexical::splitpath(kind, &path, nofile);
        Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(vec![
                Value::str(volume),
                Value::str(dir),
                Value::str(file),
            ])),
            crate::value::ArrayKind::List,
        ))
    }

    /// `IO::Spec::*.split($path)`: the volume, dirname and basename as an `IO::Path::Parts`.
    // Cost: O(n), n = path length.
    pub(crate) fn io_spec_split(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        let (volume, dirname, basename) = io_spec_lexical::split(kind, &str_arg(args, 0));
        let mut hash = std::collections::HashMap::new();
        hash.insert("volume".to_string(), Value::str(volume));
        hash.insert("dirname".to_string(), Value::str(dirname));
        hash.insert("basename".to_string(), Value::str(basename));
        Ok(Value::make_instance(
            crate::sym!("IO::Path::Parts"),
            hash,
        ))
    }

    /// `IO::Spec::*.join($volume, $dirname, $basename)`: the path they make.
    // Cost: O(n), n = total input length.
    pub(crate) fn io_spec_join(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        Ok(Value::str(io_spec_lexical::join(
            kind,
            &str_arg(args, 0),
            &str_arg(args, 1),
            &str_arg(args, 2),
        )))
    }

    /// `IO::Spec::*.splitdir($path)`: the directory's segments as a list.
    // Cost: O(n), n = path length.
    pub(crate) fn io_spec_splitdir(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        let is_win32 = kind == SpecKind::Win32;
        let path = args
            .first()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        if path.is_empty() {
            return Ok(Value::array_with_kind(
                crate::gc::Gc::new(crate::value::ArrayData::new(vec![
                    Value::str_from(""),
                ])),
                crate::value::ArrayKind::List,
            ));
        }
        let parts: Vec<Value> = if is_win32 {
            path.split(['/', '\\'])
                .map(|s| Value::str(s.to_string()))
                .collect()
        } else {
            path.split('/').map(|s| Value::str(s.to_string())).collect()
        };
        Ok(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(parts)),
            crate::value::ArrayKind::List,
        ))
    }

    /// `IO::Spec::*.catpath($volume, $dir, $file)`: the path they make.
    // Cost: O(n), n = total input length.
    pub(crate) fn io_spec_catpath(kind: SpecKind, args: &[Value]) -> Result<Value, RuntimeError> {
        Ok(Value::str(io_spec_lexical::catpath(
            kind,
            &str_arg(args, 0),
            &str_arg(args, 1),
            &str_arg(args, 2),
        )))
    }
}
