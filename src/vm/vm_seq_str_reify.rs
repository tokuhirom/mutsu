//! The reify a string context runs on a `Seq` whose source has not been
//! pulled yet, shared by the `~` operand coercion and string interpolation.

use super::*;

impl Interpreter {
    /// A `Seq` whose source has not been pulled yet (an `IO::Handle.lines` /
    /// `.words` read, or `Seq.new($iterator)`) reaches a string context
    /// through an operand coercion or an interpolation, not through method
    /// dispatch, so the `.Str` reify guard never ran and the pure stringifier
    /// would see an empty or opaque body. Route it through the very guard
    /// `.Str` itself uses: `"Str"` is not a `seq_consumes` entry, so this
    /// REIFIES (marking the body retained) without consuming it, matching
    /// rakudo's `multi method Str(Seq:D:) { self.cache.Str }`: `~$s; ~$s` and
    /// `"$s"; "$s"` all answer the elements, and a later `.List` still works.
    ///
    /// Tag-probed (`is_seq_value`): the `~` coercion also runs on every
    /// operand in grammar-action code, where an unconditional `view()` would
    /// materialize a lazy Match (`tests/lazy_match_no_eager_materialization.rs`).
    // Cost: O(1) for anything but an unpulled Seq; then the pull of its source.
    pub(super) fn reify_unpulled_seq_for_str(&mut self, v: Value) -> Result<Value, RuntimeError> {
        // `for $seq { "$_" }` binds the itemized Seq (#24074).
        let v = if !v.is_scalar_leaf()
            && !v.is_lazy_match_value()
            && let ValueView::Scalar(inner) = v.view()
            && inner.is_seq_value()
        {
            inner.clone()
        } else {
            v
        };
        // `"$channel.list()"`, also inside a list.
        self.pull_lists_for_str(&v)?;
        self.read_hyper_seq(&v, crate::value::HyperRead::Cache)?;
        if v.is_seq_value()
            && let ValueView::Seq(body) = v.view()
            && body.needs_touch()
        {
            return self.reify_or_consume_seq_target(v, "Str");
        }
        Ok(v)
    }
}
