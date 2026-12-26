//! `DYNAMIC::{key}` for a key known only when it runs (#24404).
//!
//! Up to 6.d a `$*x` is searched for in the calling frames and any other name
//! in the scopes around the code, so the key's second character chooses
//! between the two stashes. A key written out was told apart before
//! (`ast::plain_dynamic_names`).

use super::Compiler;
use super::runtime_key_store::KEY_SLOT;
use crate::ast::{BinaryForm, Expr, IndexSpelling, Literal};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;

/// Whether `key` spells a dynamic: its second character is `*`.
// Cost: O(1).
pub(super) fn spells_dynamic(key: &Expr) -> Expr {
    Expr::Binary {
        left: Box::new(Expr::MethodCall {
            target: Box::new(key.clone()),
            name: Symbol::intern("substr"),
            args: vec![
                Expr::Literal(Literal::int(1)),
                Expr::Literal(Literal::int(1)),
            ],
            modifier: None,
            quoted: false,
            sugar: false,
        }),
        op: TokenKind::Ident("eq".to_string()),
        right: Box::new(Expr::Literal(Literal::str("*".to_string()))),
        form: BinaryForm::Infix,
    }
}

/// Whether plain names of `DYNAMIC::` are lexical ones.
// Cost: O(1).
pub(super) fn plain_names_are_lexical() -> bool {
    !super::compile_inputs::current_language_version_starts_with("6.e")
}

impl Compiler {
    /// Compile `make(DYNAMIC::{index})`, choosing the stash by the key.
    /// `false` when nothing is left to choose.
    // Cost: O(n), n = size of what `make` builds (it is compiled twice).
    pub(super) fn compile_dynamic_key_choice(
        &mut self,
        target: &Expr,
        index: &Expr,
        make: impl Fn(Expr) -> Expr,
    ) -> bool {
        let chosen = match index {
            Expr::Literal(_) | Expr::ArrayLiteral(_) | Expr::ArrayVar(_) => true,
            Expr::Var(held) => held.starts_with(KEY_SLOT),
            _ => false,
        };
        if chosen
            || !matches!(target, Expr::PseudoStash(stash) if stash == "DYNAMIC::")
            || !plain_names_are_lexical()
        {
            return false;
        }
        let (_, held) = self.outside_container_position(|c| c.hold_stash_key(index));
        let entry = |stash: &str| {
            Box::new(make(Expr::Index {
                target: Box::new(Expr::PseudoStash(stash.to_string())),
                index: Box::new(held.clone()),
                is_positional: false,
                spelling: IndexSpelling::Subscript,
            }))
        };
        self.compile_expr(&Expr::Ternary {
            cond: Box::new(spells_dynamic(&held)),
            then_expr: entry("DYNAMIC::"),
            else_expr: entry("LEXICAL::"),
        });
        true
    }

    /// Compile the read `LEXICAL::{index}` as a choice of the variables that
    /// the scopes around this code declare further down, which the run-time
    /// stash does not list yet. `false` when there is none.
    // Cost: O(n log n), n = names the scopes declare, plus one read of each
    // variable declared further down.
    pub(super) fn compile_later_lexical_choice(&mut self, target: &Expr, index: &Expr) -> bool {
        if self.later_keys_ruled_out
            || matches!(
                index,
                Expr::Literal(_) | Expr::ArrayLiteral(_) | Expr::ArrayVar(_)
            )
            || !matches!(target, Expr::PseudoStash(stash) if stash == "LEXICAL::")
        {
            return false;
        }
        let mut keys = self.stash_variable_keys("LEXICAL::").unwrap_or_default();
        keys.retain(|key| {
            let name = key.strip_prefix('$').unwrap_or(key);
            self.lexical_name_to_store(name.to_string())
                .is_some_and(|stored| stored != name)
        });
        if keys.is_empty() {
            return false;
        }
        let entry = |key: Expr| Expr::Index {
            target: Box::new(target.clone()),
            index: Box::new(key),
            is_positional: false,
            spelling: IndexSpelling::Subscript,
        };
        let saved = std::mem::replace(&mut self.later_keys_ruled_out, true);
        self.compile_choice_of_keys(keys, index, entry, entry);
        self.later_keys_ruled_out = saved;
        true
    }

    /// Compile the read of `$::('LEXICAL::x')` as `LEXICAL::<$x>` when a scope
    /// around here declares the variable. `false` for any other name.
    // Cost: as `compile_declared_lexical_entry`.
    pub(super) fn compile_declared_symbolic_name(&mut self, sigil: &str, name: &Expr) -> bool {
        let Expr::Literal(name) = name else {
            return false;
        };
        let Some(bare) = name.as_str().and_then(|n| n.strip_prefix("LEXICAL::")) else {
            return false;
        };
        let key = Expr::Literal(Literal::str(format!("{sigil}{bare}")));
        self.compile_declared_lexical_entry(&Expr::PseudoStash("LEXICAL::".to_string()), &key)
    }

    /// Compile `LEXICAL::<$x>` as the plain `$x` when a scope around here
    /// declares it, so the code captures it. `false` for any other key.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn compile_declared_lexical_entry(&mut self, target: &Expr, index: &Expr) -> bool {
        if !matches!(target, Expr::PseudoStash(stash) if stash == "LEXICAL::") {
            return false;
        }
        let Expr::Literal(key) = index else {
            return false;
        };
        let Some(key) = key.as_str() else {
            return false;
        };
        let named = |name: &str| name.starts_with(|c: char| c.is_alphabetic());
        let name = match key.split_at_checked(1) {
            _ if key.contains("::") => return false,
            Some(("$", name)) if named(name) => name.to_string(),
            Some(("@" | "%", name)) if named(name) => key.to_string(),
            _ => return false,
        };
        // One declared further down is read through its shared cell.
        let Some(name) = self.lexical_name_to_store(name) else {
            return false;
        };
        let variable = match name.split_at_checked(1) {
            Some(("@", name)) => Expr::ArrayVar(name.to_string()),
            Some(("%", name)) => Expr::HashVar(name.to_string()),
            _ => Expr::Var(name),
        };
        self.code.names_enclosing_scope = true;
        self.compile_expr(&variable);
        true
    }
}
