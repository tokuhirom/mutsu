//! The questions the frontend asks the RakuAST object model (ADR-21905 D5).
//! The object model stays in `mutsu` when the frontend moves to the syntax
//! crate; it installs its answers here. With none installed (a parse with no
//! runtime) every question has the frontend's own answer: nothing declared
//! ahead, nothing to rewrite.

use super::RakuAstNode;
use crate::ast::HostValue;

/// The object model's answers.
pub(crate) struct ModelHooks {
    /// The type a package node's `meta-object` already declared (ADR-17472).
    pub(crate) declared_type: fn(&RakuAstNode) -> Option<HostValue>,
    /// A unit variable a package declared ahead closes over: the binding of
    /// the shared container and the assignment of the initializer (#17522).
    pub(crate) unit_var_rewrite: fn(&RakuAstNode) -> Option<(RakuAstNode, Option<RakuAstNode>)>,
}

static HOOKS: std::sync::OnceLock<&'static ModelHooks> = std::sync::OnceLock::new();

/// Install the object model's answers. The first install wins.
// Cost: O(1).
pub(crate) fn install(hooks: &'static ModelHooks) {
    let _ = HOOKS.set(hooks);
}

/// The installed answers, if any.
// Cost: O(1).
#[inline]
pub(crate) fn hooks() -> Option<&'static ModelHooks> {
    HOOKS.get().copied()
}

/// [`ModelHooks::declared_type`].
// Cost: the object model's lookup.
pub(crate) fn declared_type(node: &RakuAstNode) -> Option<HostValue> {
    (hooks()?.declared_type)(node)
}

/// [`ModelHooks::unit_var_rewrite`].
// Cost: the object model's rewrite.
pub(crate) fn unit_var_rewrite(node: &RakuAstNode) -> Option<(RakuAstNode, Option<RakuAstNode>)> {
    (hooks()?.unit_var_rewrite)(node)
}
