//! How a module's file is spelled where Raku code can see it.
//!
//! Rakudo spells the file of a module's compilation unit with the name it was
//! loaded under appended: `$?FILE` inside `Foo::Bar`, and the `.file` of every
//! frame running its code, read `"/abs/lib/Foo/Bar.rakumod (Foo::Bar)"`. The
//! same spelling appears in a backtrace's text (`in sub x at /abs/... (Foo::Bar)
//! line 4`). mutsu follows it (maintainer decision on #19244, 2026-12-04).
//!
//! Only the spelling changes. Internally a module is still identified by its
//! plain path (unit lookup, precompilation, source reads), so the suffix is
//! applied where a file name is handed to Raku code: the `$?FILE` fold, the
//! frames of a `Backtrace` and of `callframe`, and the backtrace text.

use std::borrow::Cow;
use std::collections::HashMap;
use std::sync::{LazyLock, RwLock};

/// Module source path -> the name it was first loaded under.
static NAMES: LazyLock<RwLock<HashMap<String, String>>> =
    LazyLock::new(|| RwLock::new(HashMap::new()));

/// Record that the module file `path` is loaded as `module`. The first load
/// names the file, as rakudo's precompiled unit keeps the short-name it was
/// first compiled for.
// Cost: O(p + m), p and m = the lengths of `path` and `module`.
pub(crate) fn note(path: &str, module: &str) {
    if module.is_empty() {
        return;
    }
    let mut names = NAMES
        .write()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    names
        .entry(path.to_string())
        .or_insert_with(|| module.to_string());
}

/// The spelling of the file `path` that Raku code sees: `"path (Module)"` for
/// a loaded module's file, `path` itself for anything else (the program, an
/// `EVAL`, a setting frame).
// Cost: O(p), p = the length of `path` (one hash probe).
pub(crate) fn display(path: &str) -> Cow<'_, str> {
    let names = NAMES
        .read()
        .unwrap_or_else(std::sync::PoisonError::into_inner);
    match names.get(path) {
        Some(module) => Cow::Owned(format!("{path} ({module})")),
        None => Cow::Borrowed(path),
    }
}

/// [`display`] of an owned path.
// Cost: as [`display`].
pub(crate) fn display_owned(path: String) -> String {
    match display(&path) {
        Cow::Owned(spelled) => spelled,
        Cow::Borrowed(_) => path,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_noted_module_file_carries_its_name() {
        note("/tmp/x/lib/Display/Test.rakumod", "Display::Test");
        assert_eq!(
            display("/tmp/x/lib/Display/Test.rakumod"),
            "/tmp/x/lib/Display/Test.rakumod (Display::Test)"
        );
        assert_eq!(display("/tmp/x/script.raku"), "/tmp/x/script.raku");
    }

    #[test]
    fn the_first_load_names_the_file() {
        note("/tmp/x/lib/First.rakumod", "First");
        note("/tmp/x/lib/First.rakumod", "Second");
        assert_eq!(
            display("/tmp/x/lib/First.rakumod"),
            "/tmp/x/lib/First.rakumod (First)"
        );
    }
}
