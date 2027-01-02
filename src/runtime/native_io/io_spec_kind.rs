//! Which `IO::Spec` class a call's receiver is (ADR-11276 §9.19): the one thing
//! the path primitives of `io_spec_paths` and `io_spec_split` branch on.

use crate::value::{Value, ValueView};

/// The `IO::Spec` family: `Unix` is the base, the others differ from it by
/// separator, volume and root rules.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(crate) enum SpecKind {
    Unix,
    Win32,
    Cygwin,
    Qnx,
}

impl SpecKind {
    /// The kind of the `IO::Spec` class `target` is the type object or an
    /// instance of, `None` for any other value.
    // Cost: O(1), one string compare per class.
    pub(crate) fn of(target: &Value) -> Option<SpecKind> {
        let class = match target.view() {
            ValueView::Package(name) => name,
            ValueView::Instance { class_name, .. } => class_name,
            _ => return None,
        };
        match class.as_str() {
            "IO::Spec::Unix" => Some(SpecKind::Unix),
            "IO::Spec::Win32" => Some(SpecKind::Win32),
            "IO::Spec::Cygwin" => Some(SpecKind::Cygwin),
            "IO::Spec::QNX" => Some(SpecKind::Qnx),
            _ => None,
        }
    }
}

impl SpecKind {
    /// Every class whose rows `owners` names.
    pub(crate) const CLASS_OWNERS: [&'static str; 5] = [
        "IO::Spec::Unix",
        "IO::Spec::Win32",
        "IO::Spec::Cygwin",
        "IO::Spec::QNX",
        "IO::Spec",
    ];

    /// The kind an `IO::Path`'s `SPEC` attribute names, the platform's without
    /// one.
    // Cost: O(1), one string compare per class.
    pub(crate) fn of_attr(spec: Option<&Value>) -> SpecKind {
        spec.and_then(SpecKind::of).unwrap_or(SpecKind::platform())
    }

    /// The classes whose rows the table answers this class's methods from, most
    /// derived first: Rakudo's `IO::Spec::Win32` is an `IO::Spec::Unix`, so it
    /// answers what it does not override from the `Unix` rows, and every class
    /// answers `select` from the `IO::Spec` row.
    // Cost: O(1).
    pub(crate) const fn owners(self) -> &'static [&'static str] {
        match self {
            SpecKind::Unix => &["IO::Spec::Unix", "IO::Spec"],
            SpecKind::Win32 => &["IO::Spec::Win32", "IO::Spec::Unix", "IO::Spec"],
            SpecKind::Cygwin => &["IO::Spec::Cygwin", "IO::Spec::Unix", "IO::Spec"],
            SpecKind::Qnx => &["IO::Spec::QNX", "IO::Spec::Unix", "IO::Spec"],
        }
    }
}

impl SpecKind {
    /// The class `IO::Spec.select($token)` answers for an OS name, as Rakudo's
    /// table spells it (case-insensitively): the DOS family is `Win32`,
    /// `cygwin` is `Cygwin`, `qnx`/`nto` is `QNX`, and every other name is
    /// `Unix`.
    // Cost: O(n), n = chars of the token (it is lowercased once).
    pub(crate) fn select(token: &str) -> SpecKind {
        match token.to_lowercase().as_str() {
            "mswin32" | "os2" | "dos" | "symbian" | "netware" | "win32" => SpecKind::Win32,
            "cygwin" => SpecKind::Cygwin,
            "qnx" | "nto" => SpecKind::Qnx,
            _ => SpecKind::Unix,
        }
    }

    /// The kind `$*SPEC` is on the platform mutsu was built for.
    // Cost: O(1).
    pub(crate) const fn platform() -> SpecKind {
        if cfg!(target_os = "windows") {
            SpecKind::Win32
        } else {
            SpecKind::Unix
        }
    }

    /// The class this kind is.
    // Cost: O(1).
    pub(crate) const fn class_name(self) -> &'static str {
        match self {
            SpecKind::Unix => "IO::Spec::Unix",
            SpecKind::Win32 => "IO::Spec::Win32",
            SpecKind::Cygwin => "IO::Spec::Cygwin",
            SpecKind::Qnx => "IO::Spec::QNX",
        }
    }
}
