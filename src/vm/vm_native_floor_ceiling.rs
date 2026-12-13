use super::*;

impl Interpreter {
    /// The `floor`/`ceiling` free-function special case documented at its
    /// call site in [`Self::try_native_function`]. `None` for every other
    /// name/shape, so the caller falls through to the ordinary native table
    /// (which still owns the NaN/Infinite/Int/Rat/Complex/Instance arms, and
    /// the native `Num` case: a declared-native argument, `bit 0` set,
    /// returns `None` here and reaches that table's `Value::num(...)` arm
    /// unchanged).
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
    pub(super) fn try_native_floor_ceiling(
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
        let is_declared_native = literal_native_args & 1 != 0;
        if is_declared_native {
            return None;
        }
        let rounded = if name == "floor" { f.floor() } else { f.ceil() };
        Some(Ok(Value::int(rounded as i64)))
    }
}
