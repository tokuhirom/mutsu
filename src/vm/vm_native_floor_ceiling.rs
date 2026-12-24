use super::*;

/// `floor`/`ceiling` called on a declared native `num` (`my num $n; floor($n)`),
/// which answers a `num` where the ordinary native table answers the `Int` a
/// boxed `Num` rounds to. `None` for every other name and argument.
///
/// The call site's `literal_native_args` is normally a per-position "was this
/// argument written as a literal" mask for multi-dispatch ranking
/// (`unwrap_varref_for_dispatch_at`); the compiler's
/// `literal_native_args_mask` special-cases exactly these three
/// (single-argument) callee names to carry a different bit instead --
/// whether the sole argument's call-site SHAPE is a genuinely declared
/// native scalar (see `Compiler::is_declared_native_arg`). A plain
/// variable argument is unwrapped to its bare value well before this
/// point (`normalize_call_args_for_target` strips the `VarRef` tag for
/// any name with no user-declared candidate, builtins included), so the
/// mask -- the call's [`CallSite`](crate::runtime::call_site::CallSite)
/// fact -- is the only surviving signal.
// Cost: O(1).
pub(crate) fn try_native_floor_ceiling(
    name_sym: crate::symbol::Symbol,
    args: &[Value],
    literal_native_args: u32,
) -> Option<Result<Value, RuntimeError>> {
    let name = name_sym.as_str();
    if !matches!(name, "floor" | "ceiling" | "ceil") || args.len() != 1 {
        return None;
    }
    let ValueView::Num(f) = args[0].unwrap_varref().view() else {
        return None;
    };
    if f.is_nan() || f.is_infinite() {
        return None;
    }
    if literal_native_args & 1 == 0 {
        return None;
    }
    Some(Ok(Value::num(if name == "floor" {
        f.floor()
    } else {
        f.ceil()
    })))
}
