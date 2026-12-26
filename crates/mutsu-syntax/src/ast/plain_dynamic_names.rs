//! `DYNAMIC::<$x>`: a name without the `*` of a dynamic (#24404).
//!
//! Up to 6.d such a name is looked up in the scopes around the code that
//! spells it, as `LEXICAL::<$x>` is; only a `$*x` is searched for in the
//! calling frames. The rewrite says so: every such name written out becomes
//! its `LEXICAL::` spelling. A key known only at run time is told apart where
//! it is compiled.
//!
//! From 6.e on `DYNAMIC::` holds the variables of the calling frames that are
//! declared `is dynamic`, and nothing is rewritten.

use super::{Expr, Stmt};

const DYNAMIC: &str = "DYNAMIC::";
const LEXICAL: &str = "LEXICAL::";

/// Whether the stash key `key` (`$x`, `&f`, `K`) spells no dynamic.
// Cost: O(1).
fn is_plain(key: &str) -> bool {
    !key.is_empty()
        && !key
            .trim_start_matches(['$', '@', '%', '&'])
            .starts_with('*')
}

/// Whether `key` is a plain key written out.
// Cost: O(1).
fn is_plain_literal(key: &Expr) -> bool {
    matches!(key, Expr::Literal(key) if key.as_str().is_some_and(is_plain))
}

/// Whether `index` names plain keys only, all of them written out.
// Cost: O(n), n = keys of the slice.
fn spells_plain_keys(index: &Expr) -> bool {
    match index {
        Expr::ArrayLiteral(keys) => !keys.is_empty() && keys.iter().all(is_plain_literal),
        key => is_plain_literal(key),
    }
}

/// `DYNAMIC::x` as `LEXICAL::x`, in place, behind the sigil if there is one.
// Cost: O(l), l = length of `name`.
fn rename_variable(name: &mut String) {
    let bare = name.trim_start_matches(['@', '%', '&']);
    let sigil = name.len() - bare.len();
    let Some(plain) = bare.strip_prefix(DYNAMIC) else {
        return;
    };
    if is_plain(plain) && !plain.contains("::") {
        name.replace_range(sigil..sigil + DYNAMIC.len(), LEXICAL);
    }
}

/// Rewrite `expr` itself when it names a plain variable through `DYNAMIC::`.
// Cost: O(l), l = length of the name.
pub(super) fn rename(expr: &mut Expr) {
    match expr {
        Expr::Index { target, index, .. } => {
            if let Expr::PseudoStash(stash) = target.as_mut()
                && stash == DYNAMIC
                && spells_plain_keys(index)
            {
                *stash = LEXICAL.to_string();
            }
        }
        Expr::IndexAssign {
            target,
            index,
            value,
            ..
        } => {
            // No key of `DYNAMIC::` can be bound.
            if let Expr::PseudoStash(stash) = target.as_mut()
                && stash == DYNAMIC
                && !matches!(value.as_ref(), Expr::IndexBindValue(_))
                && spells_plain_keys(index)
            {
                *stash = LEXICAL.to_string();
            }
        }
        Expr::Var(name) | Expr::ArrayVar(name) | Expr::HashVar(name) | Expr::CodeVar(name) => {
            rename_variable(name);
        }
        Expr::AssignExpr {
            name,
            is_bind: false,
            ..
        } => rename_variable(name),
        // `$::('DYNAMIC::x')`.
        Expr::SymbolicDeref { expr: name, .. } => {
            if let Expr::Literal(literal) = name.as_mut()
                && let Some(text) = literal.as_str()
                && text.starts_with(DYNAMIC)
            {
                let mut text = text.to_string();
                rename_variable(&mut text);
                *literal = super::Literal::str(text);
            }
        }
        _ => {}
    }
}

/// Rewrite the target of the assignment `stmt`.
// Cost: O(l), l = length of the name.
pub(super) fn rename_target(stmt: &mut Stmt) {
    if let Stmt::Assign { name, op, .. } = stmt
        && !matches!(op, super::AssignOp::Bind)
    {
        rename_variable(name);
    }
}
