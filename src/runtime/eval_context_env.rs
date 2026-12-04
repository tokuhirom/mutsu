//! The lexical scope an `EVAL $code, :context(CALLER::)` resolves names in
//! (#20268).
//!
//! A `CALLER::` stash records which `callframe_stack` entry it describes
//! ([`Interpreter::STASH_CALLER_FRAME_ATTR`]), and that entry keeps the
//! calling frame's env. The snippet is compiled and run against a child of
//! that env, so a name the caller declares wins over a same-named variable of
//! the scope `EVAL` itself was called from: `my $x = 9; f()` with
//! `sub f { EVAL q{$x}, :context(CALLER::) }` sees 9, not a file-level `$x`.

use super::*;

impl Interpreter {
    /// The env of the frame a `CALLER::` stash `ctx` describes, or `None` for
    /// any other context value (`MY::`, a package stash) or a frame that has
    /// returned.
    // Cost: O(1).
    pub(crate) fn eval_context_env(&self, ctx: &Value) -> Option<crate::env::Env> {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = ctx.view()
        else {
            return None;
        };
        if !crate::value::types::is_stash_class_name(class_name.as_str()) {
            return None;
        }
        let index = attributes
            .as_map()
            .get(Self::STASH_CALLER_FRAME_ATTR)
            .and_then(Value::as_int)
            .and_then(|i| usize::try_from(i).ok())?;
        self.callframe_stack.get(index).map(|entry| entry.env.clone())
    }
}
