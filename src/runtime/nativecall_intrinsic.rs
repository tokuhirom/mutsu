//! ADR-22471 D1: a call of an `is native` routine runs the pinned
//! NativeCall's replacement closure as a VM intrinsic.
//!
//! Upstream NativeCall's backend-neutral `setup-nativecall` binds every
//! native routine's `$!do` to
//!
//! ```raku
//! -> |c {
//!     self!setup unless nqp::unbox_i($!call);
//!     my Mu $args := nqp::getattr(nqp::decont(c), Capture, '@!list');
//!     my int $nr-args = nqp::elems($args);
//!     self!arity-error(c) if $nr-args != $!arity;
//!     if $!any-callbacks { ... }
//!     my $result := nqp::nativecall($!rettype, self, $args);
//!     nqp::eqaddr(nqp::decont($!ret-constraint), Mu) || ... ?? $result !! ...throw
//! }
//! ```
//!
//! Interpreting that closure costs ~120k instructions per call against ~13k
//! for `nqp::nativecall` itself (#22471). When the body is that closure, as
//! the pinned hash proves ([`is_pinned_nativecall_source`]), and the call is
//! on its common path, the VM does the closure's work directly:
//!
//! - `$!call` is built (`!setup` has run), else the closure runs `!setup`;
//! - no argument is a named one (a `Pair`), and the count equals `$!arity`,
//!   else the closure raises upstream's own arity error;
//! - `$!any-callbacks` is unset, else the closure converts the callbacks;
//! - `$!ret-constraint` is `Mu`, else the closure checks the return.
//!
//! On that path the closure reduces to `nqp::nativecall($!rettype, self,
//! @!list)`, which is what this runs: the same Rust function the op runs, so
//! every conversion (`is rw`, `CStruct`/`CArray`/`Pointer` arguments, `Str`
//! encoding, the return boxing) is the op's own. Any other case returns
//! `None` and the closure runs. Nothing is cached between calls: the guard
//! reads the routine's attributes at each call, so a re-`setup`, a later
//! `.wrap` (a second chain entry, checked by the caller) or a cleared
//! `$!call` is seen by the next call. `MUTSU_NATIVECALL_INTRINSICS=0` turns
//! the intrinsic off.

use super::*;

/// The role upstream NativeCall's `is native` trait composes into a routine.
const NATIVE_ROLE: &str = "NativeCall::Native";

use crate::runtime::begin_replay::native_trait::{code_source_file, is_pinned_nativecall_source};
use crate::runtime::nativecall_info::{self, CallsiteKey};

/// Whether ADR-22471's intrinsics are on (`MUTSU_NATIVECALL_INTRINSICS=0`
/// turns them off, for bisecting and for the parity tests).
// Cost: O(1) after the first query.
pub(crate) fn nativecall_intrinsics_enabled() -> bool {
    static ENABLED: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ENABLED.get_or_init(|| {
        std::env::var("MUTSU_NATIVECALL_INTRINSICS").map_or(true, |v| v != "0")
    })
}

impl Interpreter {
    /// Run the call of `routine`, a native routine whose wrap chain is the
    /// single `$!do` body `body`, with `args` (see the module docs). `None` when the body is
    /// not the pinned replacement closure or the call is off its common path:
    /// the caller then runs the chain.
    // Cost: O(a + r) besides the FFI call, a = arguments, r = role
    // attributes of the routine.
    pub(crate) fn try_native_call_intrinsic(
        &mut self,
        routine: &Value,
        body: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if !nativecall_intrinsics_enabled() {
            return None;
        }
        let ValueView::Sub(data) = body.view() else {
            return None;
        };
        if !data
            .source_file_sym()
            .or_else(|| code_source_file(body))
            .is_some_and(is_pinned_nativecall_source)
        {
            return None;
        }
        // The routine called, whose `Native` role attributes the closure
        // reads as `self`: `does` on a routine stores its composition in the
        // routine's identity cell (ADR-11827), so view the value through it.
        let routine = Self::routine_current_view(routine).unwrap_or_else(|| routine.clone());
        let (_, layers) = crate::value::peel_mixins(&routine);
        if layers.is_empty() {
            return None;
        }
        // `$!x` in the role's closure reads the `Native` role's own cell
        // (`role_attribute_key`): a composition can hold another role's
        // attribute of the same name.
        let native = layers
            .iter()
            .find(|layer| {
                layer.contains_key(crate::meta_ns::MetaNs::RoleId.str_key_for_str(NATIVE_ROLE))
            })?;
        let attr = |name: &str| {
            let key = native.role_attribute_key(NATIVE_ROLE, name);
            native
                .attributes()
                .as_map()
                .get(key)
                .map(|v| v.deref_container())
        };
        if attr("any-callbacks").is_none_or(|v| v.truthy()) {
            return None;
        }
        let arity = attr("arity")?;
        if !matches!(arity.view(), ValueView::Int(n) if usize::try_from(n).ok() == Some(args.len())) {
            return None;
        }
        if !attr("ret-constraint")
            .is_some_and(|v| matches!(v.view(), ValueView::Package(name) if name == crate::sym!("Mu")))
        {
            return None;
        }
        let rettype = attr("rettype")?;
        if args.iter().any(|a| a.unwrap_varref().is_any_pair_value()) {
            return None;
        }
        // An `is rw` argument still passed by name (a file-scope variable)
        // is written back by the closure's capture binding: leave it to it.
        if args.iter().any(|a| matches!(a.view(), ValueView::VarRef { .. }))
            && Self::routine_has_rw_param(&routine)
        {
            return None;
        }
        // `$!call` built: what `nqp::unbox_i($!call)` answers.
        let callsite = self.box_target_operand("nativecall", routine.clone()).ok()?;
        CallsiteKey::of(&callsite).and_then(nativecall_info::load_callsite)?;
        Some(self.nqp_nativecall(&[rettype, routine.clone(), Value::vm_array(args.to_vec())]))
    }

    /// Whether the native routine declares an `is rw` positional parameter.
    // Cost: O(p), p = parameters.
    fn routine_has_rw_param(routine: &Value) -> bool {
        let inner = crate::value::peel_mixins(routine).0;
        let ValueView::Sub(sub) = inner.view() else {
            return true;
        };
        sub.param_defs
            .iter()
            .any(|pd| !pd.named && pd.traits.iter().any(|t| t == "rw"))
    }
}
