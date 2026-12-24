//! Stores through a symbolic name: `$::('OUTER::x') = v`, `@::($k) = 1, 2`,
//! `$::($k)++` (#23450).
//!
//! A symbolic name spells a variable of a scope the compiler knows, so
//! `$::('OUTER::x')` is `OUTER::<$x>` and `$::($k)` is `LEXICAL::{'$' ~ $k}`.
//! Compiling it as that store checks the type, keeps an array an array and
//! shares cells as the written variable does. A name that is no such variable
//! (`$::('A::x')`, `$::('*d')`, a global) keeps the run-time store by name.

use super::Compiler;
use super::runtime_key_store::{KEY_SLOT, stash_key};
use crate::ast::{Expr, IndexSpelling, Literal};
use crate::opcode::OpCode;
use crate::token_kind::TokenKind;
use crate::value::Value;

/// The scopes a symbolic name can start with.
const SCOPES: [&str; 7] = [
    "MY::",
    "OUTER::",
    "OUTERS::",
    "LEXICAL::",
    "UNIT::",
    "CALLER::",
    "CALLERS::",
];

/// `name` split after its leading scopes (`OUTER::OUTER::x` is `OUTER::OUTER::`
/// and `x`).
// Cost: O(l), l = the length of the name.
fn split_scopes(name: &str) -> (&str, &str) {
    let mut rest = name;
    while let Some(inner) = SCOPES.iter().find_map(|scope| rest.strip_prefix(scope)) {
        rest = inner;
    }
    name.split_at(name.len() - rest.len())
}

/// The text a name expression is known to start with, and the expression of
/// what follows it (`None` when the whole name is known).
// Cost: O(n), n = size of the expression (the rest is copied).
fn known_start(name: &Expr) -> Option<(String, Option<Expr>)> {
    // The operands of `a ~ b ~ c`, last first.
    let mut parts = Vec::new();
    let mut first = name.peel_parens();
    while let Expr::Binary {
        left,
        op: TokenKind::Tilde,
        right,
        ..
    } = first
    {
        parts.push(right.as_ref());
        first = left.peel_parens();
    }
    match first {
        Expr::StringInterpolation(pieces) => parts.extend(pieces.iter().rev()),
        other => parts.push(other),
    }
    let mut start = String::new();
    let known = parts.len();
    while let Some(Expr::Literal(lit)) = parts.last()
        && let Some(text) = lit.as_str()
    {
        start.push_str(text);
        parts.pop();
    }
    if parts.len() == known {
        return None;
    }
    let rest = (!parts.is_empty())
        .then(|| Expr::StringInterpolation(parts.into_iter().rev().cloned().collect()));
    Some((start, rest))
}

/// `STASH::{key}`.
// Cost: O(1).
fn stash_entry(stash: &str, key: Expr) -> Expr {
    Expr::Index {
        target: Box::new(Expr::PseudoStash(stash.to_string())),
        index: Box::new(key),
        is_positional: false,
        spelling: IndexSpelling::Angle,
    }
}

/// What a symbolic name names.
pub(super) enum SymbolicName {
    /// `STASH::{key}`, the key with its sigil.
    Entry { stash: String, key: Expr },
    /// A variable whose name only the run time knows, looked up from here.
    AnyLexical,
}

/// The scope entry `$::(name)` spells. `None` for a name that is no lexical
/// (a package variable, a dynamic).
// Cost: O(n), n = size of `name`.
pub(super) fn symbolic_name(sigil: &str, name: &Expr) -> Option<SymbolicName> {
    if !matches!(sigil, "$" | "@" | "%") {
        return None;
    }
    let Some((start, rest)) = known_start(name) else {
        return Some(SymbolicName::AnyLexical);
    };
    let (scopes, bare) = split_scopes(&start);
    if bare.contains("::") {
        return None;
    }
    let stash = if scopes.is_empty() {
        "LEXICAL::"
    } else {
        scopes
    };
    let known = Expr::Literal(Literal::str(format!("{sigil}{bare}")));
    let key = match rest {
        None if stash_key(&format!("{}{bare}", sigil.trim_start_matches('$'))).is_none()
            || bare.starts_with('*') =>
        {
            return None;
        }
        None => known,
        Some(_) if scopes.is_empty() => return Some(SymbolicName::AnyLexical),
        Some(rest) => Expr::StringInterpolation(vec![known, rest]),
    };
    Some(SymbolicName::Entry {
        stash: stash.to_string(),
        key,
    })
}

/// Whether `name` is a name held by [`Compiler::hold_stash_key`]: the choice
/// between the variables is made, and the run-time path is what is left.
// Cost: O(1).
fn is_held(name: &Expr) -> bool {
    matches!(name, Expr::Var(held) if held.starts_with(KEY_SLOT))
}

impl Compiler {
    /// Whether a scope around here declares the variable `key` (`$x`), before
    /// or after this point.
    // Cost: O(s), s = scopes in the chain.
    pub(super) fn lexical_key_is_declared(&self, key: &str) -> bool {
        let name = key.strip_prefix('$').unwrap_or(key);
        self.local_scopes
            .iter()
            .chain(self.enclosing_scopes.iter())
            .any(|scope| scope.contains_key(name) || scope.declares(name))
    }

    /// Whether the scope `stash` is known here and has no variable `key`: a
    /// symbolic name finds a variable, it does not declare one.
    // Cost: O(n log n), n = names the scope declares.
    fn scope_lacks_symbol(&self, stash: &str, key: &Expr) -> bool {
        let Expr::Literal(lit) = key else {
            return false;
        };
        let Some(key) = lit.as_str() else {
            return false;
        };
        !matches!(key, "$_" | "$/" | "$!" | "@_" | "%_")
            && !self.lexical_key_is_declared(key)
            && self
                .stash_variable_keys(stash)
                .is_some_and(|keys| keys.binary_search_by(|k| k.as_str().cmp(key)).is_err())
    }

    /// Compile a store built by `make` over the variable a symbolic name
    /// spells; `make` gets the subscript that reads it, or the symbolic
    /// expression itself when the name is no variable known here. `false` when
    /// the run-time path is all there is.
    // Cost: O(n), n = variables of that sigil in scope, each compiling one `make`.
    pub(super) fn compile_symbolic_name_store(
        &mut self,
        sigil: &str,
        name: &Expr,
        make: impl Fn(Expr) -> Expr,
    ) -> bool {
        if is_held(name) {
            return false;
        }
        match symbolic_name(sigil, name) {
            None => false,
            Some(SymbolicName::Entry { stash, key }) => {
                if stash == "LEXICAL::"
                    && let Expr::Literal(lit) = &key
                    && !lit
                        .as_str()
                        .is_some_and(|key| self.lexical_key_is_declared(key))
                {
                    return false;
                }
                if self.scope_lacks_symbol(&stash, &key) {
                    // The run-time store refuses the name as written.
                    let (_, held) = self.hold_stash_key(name);
                    self.compile_expr(&make(Expr::SymbolicDeref {
                        sigil: sigil.to_string(),
                        expr: Box::new(held),
                    }));
                    return true;
                }
                self.compile_expr(&make(stash_entry(&stash, key)));
                true
            }
            Some(SymbolicName::AnyLexical) => {
                let keys = self.stash_variable_keys("LEXICAL::").unwrap_or_default();
                let (slot, held) = self.hold_stash_key(name);
                let mut to_end = Vec::new();
                for key in keys {
                    let Some(bare) = key.strip_prefix(sigil).filter(|b| !b.starts_with('*')) else {
                        continue;
                    };
                    self.code.emit(OpCode::GetLocal(slot));
                    let bare_idx = self.code.add_constant(Value::str(bare.to_string()));
                    self.code.emit(OpCode::LoadConst(bare_idx));
                    self.code.emit(OpCode::StrEq);
                    let to_next = self.code.emit(OpCode::JumpIfFalse(0));
                    let entry = stash_entry("LEXICAL::", Expr::Literal(Literal::str(key.clone())));
                    self.compile_expr(&make(entry));
                    to_end.push(self.code.emit(OpCode::Jump(0)));
                    self.code.patch_jump(to_next);
                }
                self.compile_expr(&make(Expr::SymbolicDeref {
                    sigil: sigil.to_string(),
                    expr: Box::new(held),
                }));
                for jump in to_end {
                    self.code.patch_jump(jump);
                }
                true
            }
        }
    }

    /// `$::(name) = value`; `false` for the run-time store.
    // Cost: as `compile_symbolic_name_store`.
    pub(super) fn compile_symbolic_name_assign(
        &mut self,
        sigil: &str,
        name: &Expr,
        value: &Expr,
    ) -> bool {
        if is_held(name) {
            return false;
        }
        // A scalar's value is evaluated once, whatever the number of variables
        // to choose from.
        let held = (sigil == "$"
            && !matches!(value, Expr::Literal(_) | Expr::Var(_))
            && matches!(symbolic_name(sigil, name), Some(SymbolicName::AnyLexical)))
        .then(|| self.hold_stash_key(value).1);
        let value = held.as_ref().unwrap_or(value);
        let compiled =
            self.compile_symbolic_name_store(sigil, name, |entry| assign_to(entry, value));
        debug_assert!(compiled || held.is_none());
        compiled
    }
}

/// `entry = value` for what `compile_symbolic_name_store` hands out.
// Cost: O(n), n = size of `entry` and `value` (they are copied).
pub(super) fn assign_to(entry: Expr, value: &Expr) -> Expr {
    match entry {
        Expr::Index {
            target,
            index,
            is_positional,
            spelling,
        } => Expr::IndexAssign {
            target,
            index,
            value: Box::new(value.clone()),
            is_positional,
            spelling,
        },
        Expr::SymbolicDeref { sigil, expr } => Expr::SymbolicDerefAssign {
            sigil,
            expr,
            value: Box::new(value.clone()),
        },
        other => other,
    }
}
