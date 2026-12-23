//! `will complain BLOCK` (`use experimental :will-complain`): the block gives
//! the end of the message of a type check that fails against the declaration.
//!
//! A declaration keeps it as the `("will complain", BLOCK)` entry of its
//! traits ([`super::routine_trait::will_entry`]).

use super::{Expr, Stmt};

/// The `will` trait's name.
pub const COMPLAIN: &str = "complain";

/// The tag of `use experimental` that allows it.
pub const TAG: &str = "will-complain";

/// The complaint block among `traits`.
// Cost: O(t), t = traits.
pub fn block_of(traits: &[(String, Option<Expr>)]) -> Option<&Expr> {
    traits
        .iter()
        .find(|(name, _)| is_entry(name))
        .and_then(|(_, block)| block.as_ref())
}

/// Whether a trait entry named `name` is a complaint.
// Cost: O(1).
pub fn is_entry(name: &str) -> bool {
    super::routine_trait::will_phase(name) == Some(COMPLAIN)
}

/// A parameter's `traits` name and argument for a complaint.
// Cost: O(1).
pub fn entry(block: Expr) -> (String, Expr) {
    (format!("will {COMPLAIN}"), block)
}

/// The complaint block among a parameter's `trait_args`.
// Cost: O(t), t = traits with an argument.
pub fn block_of_args(args: &[(String, Expr)]) -> Option<&Expr> {
    args.iter()
        .find(|(name, _)| is_entry(name))
        .map(|(_, block)| block)
}

/// A declaration without its `will complain`, and the clause's block; `None`
/// for any other statement.
// Cost: O(t) for a declaration with t traits, plus its copy when it has one.
pub fn split(stmt: &Stmt) -> Option<(Stmt, Expr)> {
    let block = match stmt {
        Stmt::VarDecl { custom_traits, .. }
        | Stmt::SubsetDecl { custom_traits, .. }
        | Stmt::ClassDecl { custom_traits, .. } => block_of(custom_traits)?.clone(),
        Stmt::EnumDecl { complaint, .. } => complaint.as_deref()?.clone(),
        _ => return None,
    };
    let mut bare = stmt.clone();
    match &mut bare {
        Stmt::VarDecl { custom_traits, .. }
        | Stmt::SubsetDecl { custom_traits, .. }
        | Stmt::ClassDecl { custom_traits, .. } => custom_traits.retain(|(t, _)| !is_entry(t)),
        Stmt::EnumDecl { complaint, .. } => *complaint = None,
        _ => {}
    }
    Some((bare, block))
}
