//! A sigilless declaration, `my \x = 5` / `my Int \x := $s`.
//!
//! The parser builds one declaration for both spellings, marked as a sigilless
//! term ([`TermMark`]: readonly, or bound when the right-hand side can denote
//! a container). The spelling itself is not part of the expansion, and rakudo
//! renders the two differently (`Initializer::Assign` / `Initializer::Bind`),
//! so the declaration carries it as `VarMarks::sigilless_decl`.
//!
//! The parser keeps the declaration as written (`ParsedStmt::SigillessDecl`);
//! its lowering builds the expansion.

use super::var_marks::{TermMark, VarMarks};
use super::{Expr, Stmt};

/// Whether `inner`, a `SyntheticBlock`'s statements, is the one-statement
/// wrapper a sigilless declaration's expansion may come in (no scope of its
/// own: the declaration belongs to the enclosing block).
// Cost: O(1).
pub(crate) fn is_single_statement_wrapper(inner: &[Stmt]) -> bool {
    inner.len() == 1
}

/// What a sigilless declaration says.
pub(crate) struct SigillessDecl<'a> {
    pub name: &'a str,
    pub expr: &'a Expr,
    pub type_constraint: Option<&'a str>,
    pub is_state: bool,
    pub is_our: bool,
    /// Written `my \x = …` rather than `my \x := …`.
    pub assigned: bool,
    /// `my \name .= method` uses an `Initializer::CallAssign` in RakuAST.
    pub call_assign: Option<(&'a crate::symbol::Symbol, &'a [Expr])>,
}

/// The compiler's form of `my \name .= method` (a readonly sigilless
/// declaration), for the declaration's initializer `expr` (the method call on
/// the declared type).
// Cost: O(1).
pub(crate) fn call_assign_expansion(
    name: String,
    expr: Expr,
    type_constraint: Option<String>,
    is_state: bool,
    is_our: bool,
) -> Stmt {
    Stmt::SyntheticBlock(vec![Stmt::VarDecl {
        marks: VarMarks {
            term: TermMark::Readonly,
            ..Default::default()
        },
        anonymous: false,
        name,
        expr,
        type_constraint,
        is_state,
        is_our,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    }])
}
