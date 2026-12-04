//! `.sort` of a `Range` or a `Seq`, answered in the VM (#20195).

use super::*;

impl Interpreter {
    /// `.sort` of a `Range` or a `Seq`: Rakudo's `Seq.sort` and `Any.sort`
    /// (`self.list.sort`), which the method table carries as owner-only
    /// interpreter rows (`any_interp_twins`) that a shape lookup does not
    /// reach. Run the one routine those rows call, `dispatch_sort_method`,
    /// instead of the by-name dispatcher's MRO walk to it. `None` for any
    /// other call, and when user code overrides `sort` on the receiver's type
    /// (`blocked`, the caller's lever-A answer).
    // Cost: O(1) to decline; the sort's own O(e log e) comparisons, e =
    // elements, to answer.
    pub(super) fn try_closed_shape_sort(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
        blocked: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        if blocked || method != "sort" || target.is_lazy_match_value() {
            return None;
        }
        if !matches!(
            target.view(),
            ValueView::Range(..)
                | ValueView::RangeExcl(..)
                | ValueView::RangeExclStart(..)
                | ValueView::RangeExclBoth(..)
                | ValueView::GenericRange { .. }
                | ValueView::Seq(..)
        ) {
            return None;
        }
        Some(self.dispatch_sort_method(target.clone(), args.to_vec()))
    }
}
