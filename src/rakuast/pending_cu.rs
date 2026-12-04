//! The parse-time side of `$*CU` (ADR-20166, #20242).

use super::{RakuAstClass, RakuAstNode, hierarchy, wrap_compunit};
use crate::value::Value;

/// Whether `name` is a class or role of the RakuAST model
/// (`RakuAST::Var::Lexical`), a core type.
// Cost: O(1) expected.
pub(crate) fn is_model_class(name: &str) -> bool {
    hierarchy::does(name, name).is_some()
}

/// The `RakuAST::CompUnit` of a unit whose parse has not finished: what a
/// `BEGIN` the parse runs reads as `$*CU`. Its statement list is empty, as
/// rakudo's is at BEGIN time; the unit fills it in place once the parse ends
/// (`Value::rakuast_fill_compunit`, #20242).
// Cost: O(1).
pub(crate) fn pending_compunit(source: &str) -> Value {
    let statements = Value::rakuast(Box::new(RakuAstNode {
        origin: Default::default(),
        class: RakuAstClass::StatementList,
        fields: Vec::new(),
    }));
    wrap_compunit(statements, source)
}
