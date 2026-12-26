//! `use experimental` where the code that asks was compiled apart from it
//! (#13346, #24599).
//!
//! Rakudo gates `pack` / `unpack`, `is cached` and `will complain` behind the
//! pragma. The parser and the undeclared-routine check judge a unit's own text.
//! `Blob.unpack` is dynamic, and the code of an `EVAL` or `.AST` is parsed
//! while its caller runs, so the pragma records the source file it appears in
//! and they ask whether the running code belongs to such a file. A file is the
//! granularity, not a lexical block: a pragma inside a block enables the whole
//! file, which only errs towards accepting code Rakudo rejects.

use crate::parser::ExperimentalTraits;
use crate::symbol::Symbol;
use std::collections::HashMap;
use std::sync::Mutex;

#[derive(Clone, Copy, Default, PartialEq, Eq)]
struct Enabled {
    pack: bool,
    traits: ExperimentalTraits,
}

static FILES: Mutex<Option<HashMap<Symbol, Enabled>>> = Mutex::new(None);

/// Record that `file` said `use experimental` with `tags`.
// Cost: O(t) expected, t = tags.
pub(crate) fn enable(file: Option<Symbol>, tags: &[String]) {
    let mut files = FILES.lock().unwrap_or_else(|e| e.into_inner());
    let enabled = files
        .get_or_insert_with(HashMap::new)
        .entry(key(file))
        .or_default();
    for tag in tags {
        match tag.as_str() {
            "pack" => enabled.pack = true,
            "cached" => enabled.traits.cached = true,
            crate::ast::will_complain::TAG => enabled.traits.will_complain = true,
            _ => {}
        }
    }
}

/// Give `eval`, the unit of an `EVAL` that code of `caller` runs, what `caller`
/// may use.
// Cost: O(1) expected.
pub(crate) fn inherit(caller: Option<Symbol>, eval: Symbol) {
    let callers = enabled(caller);
    if callers != Enabled::default() {
        let mut files = FILES.lock().unwrap_or_else(|e| e.into_inner());
        files.get_or_insert_with(HashMap::new).insert(eval, callers);
    }
}

/// Whether code of `file` may use `pack` / `unpack`.
// Cost: O(1) expected.
pub(crate) fn pack_enabled(file: Option<Symbol>) -> bool {
    enabled(file).pack
}

/// The experimental traits code of `file` may use.
// Cost: O(1) expected.
pub(crate) fn traits_enabled(file: Option<Symbol>) -> ExperimentalTraits {
    enabled(file).traits
}

fn enabled(file: Option<Symbol>) -> Enabled {
    let files = FILES.lock().unwrap_or_else(|e| e.into_inner());
    files
        .as_ref()
        .and_then(|files| files.get(&key(file)).copied())
        .unwrap_or_default()
}

fn key(file: Option<Symbol>) -> Symbol {
    file.unwrap_or_else(|| crate::sym!(""))
}
