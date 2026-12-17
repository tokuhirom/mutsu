//! The questions the frontend asks the RakuAST object model (ADR-21905 D5).
//! The object model stays in `mutsu` when the frontend moves to the syntax
//! crate; it installs its answers here. With none installed (a parse with no
//! runtime) every question has the frontend's own answer: nothing declared
//! ahead, nothing to rewrite.

use super::RakuAstNode;
use crate::ast::HostValue;

/// The binding of a declared-ahead unit variable and its initializer's
/// assignment (see [`ModelHooks::unit_var_rewrite`]).
pub type UnitVarRewrite = (RakuAstNode, Option<RakuAstNode>);

/// The object model's answers.
pub struct ModelHooks {
    /// The type a package node's `meta-object` already declared (ADR-17472).
    pub declared_type: fn(&RakuAstNode) -> Option<HostValue>,
    /// A unit variable a package declared ahead closes over: the binding of
    /// the shared container and the assignment of the initializer (#17522).
    pub unit_var_rewrite: fn(&RakuAstNode) -> Option<UnitVarRewrite>,
    /// The node of a literal value the frontend cannot spell by itself (a
    /// rational, a regex, a signature, an object).
    pub view_value_literal: fn(
        &crate::scope::NameScope,
        &crate::ast::Literal,
    ) -> Result<RakuAstNode, crate::ast::parse_failure::ParseFailure>,
    /// Whether finalization carries the literal `lit` as the parser built it
    /// (`carried::expr_carried`): a value the conversion reads back is not.
    pub literal_carried: fn(&crate::ast::Literal) -> bool,
    /// The stand-in a routine node holds when a slang's action minted it at
    /// parse time (ADR-19903): what the declaration adopts.
    pub minted_stand_in: fn(&RakuAstNode) -> Option<HostValue>,
    /// Note a value a parse-time `BEGIN` left in a variable (ADR-20166).
    pub note_begin_left: fn(&crate::ast::Literal),
    /// The pattern tree a host regex value keeps, if it is one.
    pub host_regex_tree: fn(&HostValue) -> Option<std::sync::Arc<crate::regex_tree::RegexTree>>,
    /// The host regex value with its tree replaced by `tree`.
    pub with_host_regex_tree: fn(&HostValue, crate::regex_tree::RegexTree) -> crate::ast::Literal,
}

/// The internal trait lowering puts on a declaration whose node holds a
/// minted stand-in; its argument is the stand-in routine. Internal traits
/// (`__`) are never applied as user traits.
pub const MINTED_ROUTINE_TRAIT: &str = "__mutsu_minted_routine";

/// [`ModelHooks::literal_carried`]; a host literal is not carried with no
/// object model, any other literal is.
// Cost: O(1) for a plain literal; the object model's work otherwise.
pub fn literal_carried(lit: &crate::ast::Literal) -> bool {
    // A plain constant is carried; only a host object or a regex asks.
    if lit.host().is_none() && !matches!(lit.view(), crate::ast::LitView::Regex { .. }) {
        return true;
    }
    match hooks() {
        Some(h) => (h.literal_carried)(lit),
        None => lit.host().is_none(),
    }
}

/// [`ModelHooks::minted_stand_in`].
// Cost: the object model's lookup.
pub fn minted_stand_in(node: &RakuAstNode) -> Option<HostValue> {
    (hooks()?.minted_stand_in)(node)
}

/// [`ModelHooks::note_begin_left`].
// Cost: O(1).
pub fn note_begin_left(lit: &crate::ast::Literal) {
    if let Some(h) = hooks() {
        (h.note_begin_left)(lit);
    }
}

static HOOKS: std::sync::OnceLock<&'static ModelHooks> = std::sync::OnceLock::new();

/// Install the object model's answers. The first install wins.
// Cost: O(1).
pub fn install(hooks: &'static ModelHooks) {
    let _ = HOOKS.set(hooks);
}

/// The installed answers, if any.
// Cost: O(1).
#[inline]
pub fn hooks() -> Option<&'static ModelHooks> {
    HOOKS.get().copied()
}

/// [`ModelHooks::declared_type`].
// Cost: the object model's lookup.
pub fn declared_type(node: &RakuAstNode) -> Option<HostValue> {
    (hooks()?.declared_type)(node)
}

/// [`ModelHooks::unit_var_rewrite`].
// Cost: the object model's rewrite.
pub fn unit_var_rewrite(node: &RakuAstNode) -> Option<(RakuAstNode, Option<RakuAstNode>)> {
    (hooks()?.unit_var_rewrite)(node)
}
