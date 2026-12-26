//! Names without a sigil read through `OUTER::`, `OUTERS::` and `UNIT::`: the
//! key of an enum (`OUTER::<a>`, `OUTER::a`), its type, and a name in it
//! (`OUTER::E::a`).
//!
//! The scope such a name reaches is settled at compile time. The enum itself is
//! registered at run time, so what is read is the word with which the scope's
//! own code would name it -- `E::a` for a key, which an inner scope's `a` does
//! not hide.

use super::Compiler;
use super::helpers_dynamic::OuterStash;
use crate::ast::Expr;

impl Compiler {
    /// The word that names what the scope at `depth` of the compiler's chain
    /// declares as `bare`, when that is an enum or an enum's key. `None` when an
    /// inner scope declares a type of the word's first part: the word would
    /// name that one.
    // Cost: O(s), s = scopes in the chain.
    fn outer_scope_word(&self, bare: &str, depth: usize) -> Option<String> {
        if bare.starts_with(['$', '@', '%', '&', '\\']) {
            return None;
        }
        let chain = self.full_scope_chain();
        let at = chain.len().checked_sub(1 + depth)?;
        let word = match chain[at].enum_key(bare) {
            Some(full) => full,
            None => {
                let head = bare.split_once("::").map_or(bare, |(head, _)| head);
                if !chain[at].names_type(head) {
                    return None;
                }
                bare
            }
        };
        let head = word.split_once("::").map_or(word, |(head, _)| head);
        let hidden = chain[at + 1..].iter().any(|frame| frame.names_type(head));
        (!hidden).then(|| word.to_string())
    }

    /// Emit a read of what [`Self::outer_scope_word`] finds; `false` when it
    /// finds nothing.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn emit_outer_scope_word(&mut self, bare: &str, depth: usize) -> bool {
        let Some(word) = self.outer_scope_word(bare, depth) else {
            return false;
        };
        self.compile_expr(&Expr::BareWord(word));
        true
    }

    /// Emit a read of `bare` from the nearest scope around the current one that
    /// declares it as an enum or an enum's key; `false` when none does.
    // Cost: O(s^2), s = scopes in the chain.
    pub(super) fn emit_outers_scope_word(&mut self, bare: &str) -> bool {
        let scopes = self.enclosing_scopes.len() + self.local_scopes.len();
        (1..scopes).any(|depth| self.emit_outer_scope_word(bare, depth))
    }

    /// Emit the bareword `name`, `OUTER::a`, `OUTERS::E::a` or `UNIT::E`, when it
    /// names an enum or an enum's key of the scope it reaches; `false` for any
    /// other word.
    // Cost: O(|name| + s^2), s = scopes in the chain.
    pub(super) fn emit_outer_bareword(&mut self, name: &str) -> bool {
        let mut rest = name;
        while let Some(inner) = rest.strip_prefix("OUTER::") {
            rest = inner;
        }
        for scope in ["OUTERS::", "UNIT::"] {
            if rest.len() == name.len() {
                rest = rest.strip_prefix(scope).unwrap_or(rest);
            }
        }
        if rest.is_empty() {
            return false;
        }
        match Self::parse_outer_stash(&name[..name.len() - rest.len()]) {
            Some(OuterStash::At(depth)) => {
                let depth = self.written_outer_depth(rest, depth);
                self.emit_outer_scope_word(rest, depth)
            }
            Some(OuterStash::Any) => self.emit_outers_scope_word(rest),
            Some(OuterStash::Unit) => self
                .unit_scope_depth()
                .is_some_and(|depth| self.emit_outer_scope_word(rest, depth)),
            None => false,
        }
    }
}
