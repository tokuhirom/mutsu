use super::*;
use num_traits::ToPrimitive;

/// Coerce a positional limit argument (the `$limit` of `.lines`/`.words`/`.get`
/// reads) to a row count. Accepts any non-negative numeric, including an
/// allomorph (`<3>`, `<3e0>`, `<3+0i>`) by unwrapping the `Mixin` to its inner
/// numeric. Returns `None` for non-numeric args, `*`/`Whatever`, and `+Inf`
/// (all meaning "no limit").
pub(crate) fn numeric_limit_arg(arg: &Value) -> Option<usize> {
    match arg.view() {
        ValueView::Int(i) => Some(i.max(0) as usize),
        ValueView::BigInt(bi) => Some(bi.to_usize().unwrap_or(usize::MAX)),
        ValueView::Num(f) if f.is_infinite() => None,
        ValueView::Num(f) if f >= 0.0 => Some(f as usize),
        ValueView::Rat(n, d) if d != 0 => {
            Some(((crate::value::rat_to_f64(n, d)) as i64).max(0) as usize)
        }
        ValueView::Complex(re, im) if im == 0.0 && re >= 0.0 => Some(re as usize),
        ValueView::Mixin(inner, _) => numeric_limit_arg(inner),
        _ => None,
    }
}

/// The limit of `lines($limit)` and `words($limit)` that close their handle
/// (`:close`, and every read through an `IO::Path`): rakudo counts such a limit
/// down to zero, so a negative one never ends the read.
// Cost: O(1).
pub(crate) fn closing_read_limit(arg: &Value) -> Option<usize> {
    let below_zero = matches!(arg.view(), ValueView::Int(i) if i < 0);
    if below_zero { None } else { numeric_limit_arg(arg) }
}

pub(crate) fn io_exception_failure(class_name: &str, message: String) -> Value {
    io_exception_failure_with(class_name, [("message", message)])
}

/// A `Failure` with an exception of the class `class_name` that has the text
/// attributes `attrs`.
// Cost: O(a), a = the attributes.
pub(crate) fn io_exception_failure_with<const N: usize>(
    class_name: &str,
    attrs: [(&str, String); N],
) -> Value {
    let attrs: HashMap<String, Value> = attrs
        .into_iter()
        .map(|(name, text)| (name.to_string(), Value::str(text)))
        .collect();
    let ex = Value::make_instance(Symbol::intern(class_name), attrs);
    let mut failure_attrs = HashMap::new();
    failure_attrs.insert("exception".to_string(), ex);
    crate::value::failure_class::new_failure(failure_attrs)
}

pub(crate) enum IoPathExtensionPartsSpec {
    Exact(i64),
    Range { low: i64, high: i64 },
}

pub(crate) fn io_path_missing_failure(path: &str, method: &str) -> Value {
    let message = format!("Failed to find '{}' while trying to do '.{}'", path, method);
    let mut attrs = HashMap::new();
    attrs.insert("message".to_string(), Value::str(message));
    attrs.insert("path".to_string(), Value::str(path.to_string()));
    attrs.insert("trying".to_string(), Value::str(method.to_string()));
    for unset in ["os-error", "error-code"] {
        attrs.insert(unset.to_string(), Value::package(crate::sym!("Any")));
    }
    let ex = Value::make_instance(crate::sym!("X::IO::DoesNotExist"), attrs);
    let mut failure_attrs = HashMap::new();
    failure_attrs.insert("exception".to_string(), ex);
    crate::value::failure_class::new_failure(failure_attrs)
}

#[cfg(unix)]
fn path_access(path: &Path, mode: libc::c_int) -> bool {
    use std::ffi::CString;
    use std::os::unix::ffi::OsStrExt;
    let Ok(cpath) = CString::new(path.as_os_str().as_bytes()) else {
        return false;
    };
    unsafe { libc::access(cpath.as_ptr(), mode) == 0 }
}

/// The one body of the IO::Path file tests -- the `.e`/`.f`/`.d`/`.l`/`.r`/
/// `.w`/`.x`/`.rw`/`.rwx`/`.s`/`.z` methods and `$path ~~ :r` (rakudo's Pair
/// smartmatch is the method call). `None` when the path does not exist and
/// the test needs a `stat` (the methods turn that into a
/// `X::IO::DoesNotExist` Failure, the smartmatch into False). `.s` answers
/// "is non-empty" here; the method reports the size itself.
///
/// Permission tests ask `access(2)` for the calling user, as MoarVM does,
/// not the mode bits: a mode-000 file is readable by root.
// Cost: O(1) system calls (at most three `access`).
pub(crate) fn io_file_test(path: &Path, test: &str) -> Option<bool> {
    if test == "e" {
        return Some(path.exists());
    }
    if test == "l" {
        return fs::symlink_metadata(path)
            .ok()
            .map(|m| m.file_type().is_symlink());
    }
    let meta = fs::metadata(path).ok()?;
    Some(match test {
        "f" => meta.is_file(),
        "d" => meta.is_dir(),
        "r" => path_is_readable(path),
        "w" => path_is_writable(path),
        "x" => path_is_executable(path),
        "rw" => path_is_readable(path) && path_is_writable(path),
        "rwx" => path_is_readable(path) && path_is_writable(path) && path_is_executable(path),
        "s" => meta.len() > 0,
        "z" => meta.len() == 0,
        _ => false,
    })
}

#[cfg(unix)]
pub(crate) fn path_is_readable(path: &Path) -> bool {
    path_access(path, libc::R_OK)
}

#[cfg(unix)]
pub(crate) fn path_is_writable(path: &Path) -> bool {
    path_access(path, libc::W_OK)
}

#[cfg(unix)]
pub(crate) fn path_is_executable(path: &Path) -> bool {
    path_access(path, libc::X_OK)
}

#[cfg(not(unix))]
pub(crate) fn path_is_readable(path: &Path) -> bool {
    fs::metadata(path).is_ok()
}

#[cfg(not(unix))]
pub(crate) fn path_is_writable(path: &Path) -> bool {
    fs::metadata(path)
        .map(|m| !m.permissions().readonly())
        .unwrap_or(false)
}

#[cfg(not(unix))]
pub(crate) fn path_is_executable(path: &Path) -> bool {
    fs::metadata(path).map(|m| m.is_file()).unwrap_or(false)
}

impl IoPathExtensionPartsSpec {
    pub(crate) fn select(&self, available: i64) -> Option<i64> {
        match self {
            Self::Exact(n) => {
                if *n <= available {
                    Some(*n)
                } else {
                    None
                }
            }
            Self::Range { low, high } => {
                if low > high {
                    return None;
                }
                let best = available.min(*high);
                if best < *low { None } else { Some(best) }
            }
        }
    }
}
