//! The sigilless names a pattern declares for its code: `:my \dd = 5;` and the
//! parameter of `token x(\dd)`.
//!
//! The code of a pattern is parsed where the match reaches it, apart from the
//! declaration, and `dd` or `e` on its own is a built-in. The parser is told
//! which names of the text are terms there ([`live_terms`]).

use std::collections::BTreeSet;
use std::sync::RwLock;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::ast::Stmt;

/// Every name some pattern declared so far.
static TERMS: RwLock<BTreeSet<String>> = RwLock::new(BTreeSet::new());
/// Whether [`TERMS`] holds a name.
static ANY_TERM: AtomicBool = AtomicBool::new(false);

/// Note that a pattern declares the term `name`.
// Cost: O(log t), t = the names noted.
pub(super) fn note_term(name: &str) {
    TERMS.write().unwrap_or_else(std::sync::PoisonError::into_inner).insert(name.to_string());
    ANY_TERM.store(true, Ordering::Release);
}

/// Note the terms `stmts`, the code of a pattern, declare.
// Cost: O(n), n = `stmts`, the blocks among them apart.
pub(super) fn note_declared(stmts: &[Stmt]) {
    for stmt in stmts {
        if let crate::ast::sequence!(inner) = stmt {
            note_declared(inner);
            continue;
        }
        if let Some(key) = crate::term_names::stmt_decl_storage_name(stmt)
            && let Some(name) = crate::term_names::term_spelling(&key)
        {
            note_term(name);
        }
    }
}

/// Whether code in the source `pattern` has the name of a term in it, so it is
/// to be parsed where it runs ([`live_terms`]).
// Cost: as `live_terms`.
pub(in crate::runtime) fn may_read_term(pattern: &str) -> bool {
    pattern.contains(['{', '(']) && !live_terms(pattern, |_| true).is_empty()
}

/// The names in `code` that a pattern declares, and that `is_bound` finds under
/// their term key where the code runs. A `my \e` outside of a pattern counts
/// too: its name is read as the number where the parser does not know the
/// declaration.
// Cost: O(t * n), t = the names noted and the math constants, n = the length
// of `code`.
pub(super) fn live_terms(code: &str, is_bound: impl Fn(&str) -> bool) -> Vec<String> {
    let is_live =
        |name: &str| has_word(code, name) && is_bound(&crate::term_names::term_key(name));
    let mut live: Vec<String> = crate::parser::MATH_CONSTANTS
        .iter()
        .filter(|name| is_live(name))
        .map(ToString::to_string)
        .collect();
    if ANY_TERM.load(Ordering::Acquire) {
        for name in TERMS.read().unwrap_or_else(std::sync::PoisonError::into_inner).iter() {
            if is_live(name) && !live.contains(name) {
                live.push(name.clone());
            }
        }
    }
    live
}

/// Whether `word` occurs in `code` as a name of its own.
// Cost: O(n), n = the length of `code`.
fn has_word(code: &str, word: &str) -> bool {
    let is_name = |c: char| c.is_alphanumeric() || c == '_';
    code.match_indices(word).any(|(at, _)| {
        !code[..at].ends_with(|c| is_name(c) || matches!(c, '$' | '@' | '%' | '&' | '.'))
            && !code[at + word.len()..].starts_with(is_name)
    })
}
