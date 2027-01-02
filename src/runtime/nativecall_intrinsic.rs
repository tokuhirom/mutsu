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

use crate::runtime::begin_replay::native_trait::{
    code_source_file, dispatcher_is_pinned_nativecall, fnv1a64, is_pinned_nativecall_source,
};
use crate::runtime::native_pos_ref::NativeRefKind;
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
            .source_file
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
        let keys = native.role_attribute_keys(
            NATIVE_ROLE,
            [
                crate::sym!("any-callbacks"),
                crate::sym!("arity"),
                crate::sym!("ret-constraint"),
                crate::sym!("rettype"),
                crate::sym!("call"),
            ],
        );
        let (rettype, callsite) = {
            let map = native.attributes().as_map();
            let [callbacks, arity, constraint, rettype, call] =
                keys.map(|key| map.get(key).map(|v| v.deref_container()));
            if callbacks?.truthy()
                || !matches!(arity?.view(), ValueView::Int(n) if usize::try_from(n).ok() == Some(args.len()))
                || !matches!(constraint?.view(), ValueView::Package(name) if name == crate::sym!("Mu"))
            {
                return None;
            }
            (rettype?, call?)
        };
        if args.iter().any(|a| a.unwrap_varref().is_any_pair_value()) {
            return None;
        }
        // An `is rw` argument still passed by name (a file-scope variable)
        // is written back by the closure's capture binding: leave it to it.
        if args.iter().any(|a| matches!(a.view(), ValueView::VarRef { .. }))
            && routine_has_rw_param(&routine)
        {
            return None;
        }
        // `$!call` is the role's `is box_target` attribute in the pinned
        // source, so it is the callsite `nqp::nativecall` would find on the
        // routine; it is built when a callsite is recorded for it, which is
        // what `nqp::unbox_i($!call)` answers.
        if !matches!(callsite.view(), ValueView::Instance { .. }) {
            return None;
        }
        let spec = CallsiteKey::of(&callsite).and_then(nativecall_info::load_callsite)?;
        Some(self.nativecall_built(rettype, spec, args))
    }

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

/// The pinned `NativeCall/Types.rakumod` (ADR-22471 D2): the source of the
/// typed `CArray` roles whose `AT-POS` the read intrinsic stands in for.
/// Like [`PINNED_NATIVECALL_HASH`](crate::runtime::begin_replay::native_trait::PINNED_NATIVECALL_HASH), the pin is a review: a changed file turns
/// the intrinsic off until the roles' `AT-POS` is re-read and the pin updated.
pub(crate) const PINNED_NATIVECALL_TYPES_HASH: u64 = 0xf53f_c50f_f01a_46f6;

/// Whether `path` is the pinned `NativeCall/Types.rakumod`. The last path
/// asked and its answer are remembered: every typed role's `AT-POS` comes
/// from the one file, so a read compares one string.
// Cost: O(|path|) when it is the last path asked; else O(n), n = file size.
pub(crate) fn is_pinned_nativecall_types_source(path: &str) -> bool {
    thread_local! {
        static LAST: std::cell::RefCell<Option<(Box<str>, bool)>> =
            const { std::cell::RefCell::new(None) };
    }
    LAST.with(|last| {
        let mut last = last.borrow_mut();
        if let Some((seen, pinned)) = last.as_ref()
            && **seen == *path
        {
            return *pinned;
        }
        let pinned = std::fs::read(path)
            .is_ok_and(|bytes| fnv1a64(&bytes) == PINNED_NATIVECALL_TYPES_HASH);
        *last = Some((path.into(), pinned));
        pinned
    })
}

/// [`dispatcher_is_pinned_nativecall`] for the subscript family, remembered
/// for the last dispatcher asked. The family only changes by growing
/// (`add_dispatchee`), so the dispatcher and its candidate count identify
/// the answer.
// Cost: O(c) to count the candidates, c = the family's; O(c) file checks on a
// new dispatcher.
pub(crate) fn subscript_family_is_pinned(dispatcher: &Value) -> bool {
    thread_local! {
        // The dispatcher is held, so its address names no other value.
        static LAST: std::cell::RefCell<Option<(Value, usize, bool)>> =
            const { std::cell::RefCell::new(None) };
    }
    let ValueView::Sub(data) = dispatcher.view() else {
        return false;
    };
    let Some(count) = Interpreter::captured_dispatch_candidates(&data).map(|c| c.len()) else {
        return false;
    };
    LAST.with(|last| {
        let mut last = last.borrow_mut();
        if let Some((seen, seen_count, pinned)) = last.as_ref()
            && *seen_count == count
            && let ValueView::Sub(seen_data) = seen.view()
            && crate::gc::Gc::ptr_eq(&seen_data, &data)
        {
            return *pinned;
        }
        let pinned = dispatcher_is_pinned_nativecall(dispatcher);
        *last = Some((dispatcher.clone(), count, pinned));
        pinned
    })
}

/// The `CArray` class of `NativeCall/Types.rakumod`.
pub(crate) const CARRAY_CLASS: &str = "NativeCall::Types::CArray";

/// The typed roles `CArray.^parameterize` mixes in (`NativeCall/Types.rakumod`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum TypedCArrayRole {
    Int,
    UInt,
    Num,
    /// `TypedCArray`: `Str`, `Pointer`, `CStruct` and the other object REPRs.
    Object,
}

impl TypedCArrayRole {
    /// The role a composed method came from, by its declared name
    /// (`NativeCall::Types::CArray::NumTypedCArray`, with a lexical role's
    /// `\0<id>` or a parameterization's `[...]` after it).
    // Cost: O(|role|).
    fn of_role_name(role: &str) -> Option<Self> {
        if let Some(kind) = NativeRefKind::of_typed_carray_role(role) {
            return Some(match kind {
                NativeRefKind::Int => Self::Int,
                NativeRefKind::UInt => Self::UInt,
                NativeRefKind::Num => Self::Num,
                NativeRefKind::Str => return None,
            });
        }
        let rest = role.strip_prefix("NativeCall::Types::CArray::TypedCArray")?;
        matches!(rest.as_bytes().first(), None | Some(b'\0' | b'[')).then_some(Self::Object)
    }

    /// The native reference a read of this role's element answers; `None`
    /// for `TypedCArray`, whose `AT-POS` answers a `Proxy`.
    // Cost: O(1).
    fn read_kind(self) -> Option<NativeRefKind> {
        match self {
            Self::Int => Some(NativeRefKind::Int),
            Self::UInt => Some(NativeRefKind::UInt),
            Self::Num => Some(NativeRefKind::Num),
            Self::Object => None,
        }
    }
}

impl Interpreter {
    /// ADR-22471 D2: `$c[$i]` for a typed `CArray` instance and an `Int`
    /// index, when the subscript resolves NativeCall's imported
    /// `postcircumfix:<[ ]>` family. Answers what that family's candidate
    /// answers -- `array.AT-POS($pos)`, which for the typed roles of
    /// `NativeCall/Types.rakumod` is `nqp::atposref_{i,u,n}(self, $pos)` --
    /// without running either routine. `None` leaves the read to the family.
    ///
    /// The guards, all read at each call: the family's every candidate comes
    /// from the pinned NativeCall; the instance's class declares `AT-POS`
    /// itself, only through one typed role, from the pinned `Types.rakumod`
    /// (a user subclass with its own `AT-POS` is another class); the index
    /// is an `Int`.
    // Cost: O(c + a), c = the family's candidates, a = the class's `AT-POS`
    // candidates (a few probes each; the source pins are cached).
    pub(crate) fn try_carray_read_intrinsic(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !nativecall_intrinsics_enabled() {
            return None;
        }
        let ValueView::Int(pos) = index.view() else {
            return None;
        };
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let kind = self
            .typed_carray_role(class_name, crate::sym!("AT-POS"))?
            .read_kind()?;
        let dispatcher = self.lexical_operator_dispatcher("postcircumfix:<[ ]>")?;
        if !subscript_family_is_pinned(dispatcher) {
            return None;
        }
        // `nqp::atposref_*(self, $pos)` on CArray storage (`nqp_ops_native`).
        let len = crate::runtime::nqp_ops_list::nqp_elems_len_of(target).unwrap_or(0);
        Some(
            crate::runtime::nqp_backing::resolve_index(pos, len)
                .map(|i| crate::runtime::native_pos_ref::native_pos_ref(target.clone(), i as i64, kind)),
        )
    }

    /// `TypeState::typed_carray_role_of`, remembered per (class, method)
    /// for the registry write generation: a store or read runs it on every
    /// element, and the answer changes only when a class gains a method.
    // Cost: O(1) expected, one generation read and one hash probe; a miss is
    // `typed_carray_role_of`'s.
    fn typed_carray_role(&mut self, class: Symbol, method: Symbol) -> Option<TypedCArrayRole> {
        let generation = self.types.registry_write_generation();
        if let Some(&(seen, role)) = self.caches.typed_carray_roles.get(&(class, method))
            && seen == generation
        {
            return role;
        }
        let role = self.types.typed_carray_role_of(class, method);
        self.caches
            .typed_carray_roles
            .insert((class, method), (generation, role));
        role
    }


    /// ADR-22471 amendment 1, D6: `.new` with no arguments on a typed
    /// `CArray` parameterization (`CArray[num64]`), whose `new` resolves to
    /// the pinned `CArray` class's own candidates: `new(::?CLASS:)` is
    /// `nqp::create(self)`, which this runs. `None` for any other receiver,
    /// including a subclass (another class) and a class that gained a `new`.
    // Cost: O(1) expected once `CARRAY_CLASS`'s `new` is known to be what the
    // class runs, plus the allocation; before that, `pinned_carray_new_role`'s.
    pub(crate) fn try_carray_new_intrinsic(
        &mut self,
        receiver: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !nativecall_intrinsics_enabled() {
            return None;
        }
        let ValueView::Mixin(inner, _) = receiver.view() else {
            return None;
        };
        if !matches!(inner.view(), ValueView::Package(base) if base.as_str() == CARRAY_CLASS) {
            return None;
        }
        let class = Symbol::intern(&self.types.mixin_class_of_type_object(receiver)?);
        self.pinned_carray_new_role(class)?;
        // What `nqp::create` of this mixin comes to once the composed class
        // records its array type (`nqp_create_mixin`).
        if self.types.recorded_array_type(class.as_str()).is_some()
            && self.types.is_carray_repr_class(CARRAY_CLASS)
        {
            return Some(self.create_carray_instance(class, &Value::package(class)));
        }
        Some(self.nqp_create(receiver.clone()))
    }

    /// The typed role of `class` when its `.new` is the pinned `CArray`
    /// class's own: remembered beside the element methods' roles, under the
    /// same registry write generation (a class that gains a `new` moves it).
    // Cost: O(1) expected on a hit; a miss is O(m + a), m = the class's MRO,
    // a = candidates checked.
    fn pinned_carray_new_role(&mut self, class: Symbol) -> Option<TypedCArrayRole> {
        let new = crate::sym!("new");
        let generation = self.types.registry_write_generation();
        if let Some(&(seen, role)) = self.caches.typed_carray_roles.get(&(class, new))
            && seen == generation
        {
            return role;
        }
        let role = self
            .typed_carray_role(class, crate::sym!("AT-POS"))
            .filter(|_| self.types.runs_pinned_carray_new(class));
        self.caches
            .typed_carray_roles
            .insert((class, new), (generation, role));
        role
    }

    /// ADR-22471 amendment 1, D5: `$c[$i] = $v` on a typed `CArray`, when
    /// the class's `ASSIGN-POS` is all one pinned typed role's and the value
    /// is what that role's direct candidate takes. Runs the candidate's own
    /// op (`nqp::bindpos_i`/`_u`/`_n`, or `nqp::bindpos` of the decont value
    /// for `TypedCArray`) and answers what it answers. `None` leaves the
    /// store to `ASSIGN-POS`: a type error, and a coercion other than
    /// `carray_num_element`'s, is upstream's.
    // Cost: O(a) for the role check (a = `ASSIGN-POS` candidates), plus the op.
    pub(crate) fn try_carray_store_intrinsic(
        &mut self,
        target: &Value,
        index: &Value,
        value: &Value,
    ) -> Option<Result<Value, RuntimeError>> {
        if !nativecall_intrinsics_enabled() {
            return None;
        }
        let ValueView::Int(pos) = index.view() else {
            return None;
        };
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        let role = self.typed_carray_role(class_name, crate::sym!("ASSIGN-POS"))?;
        let mut value = value.deref_container();
        if matches!(role, TypedCArrayRole::Num) {
            value = self.carray_num_element(value)?;
        }
        let op = match (role, value.view()) {
            (TypedCArrayRole::Int, ValueView::Int(_)) => "bindpos_i",
            (TypedCArrayRole::UInt, ValueView::Int(v)) if v >= 0 => "bindpos_u",
            (TypedCArrayRole::Num, ValueView::Num(_)) => "bindpos_n",
            (TypedCArrayRole::Object, _) => "bindpos",
            _ => return None,
        };
        // A native element at a non-negative index of an owned CArray is
        // what `nqp::bindpos_*` itself ends at (`nqp_backing::bind_elem`'s
        // buffer arm, after checks the typed role already settles): write it
        // straight into the element storage. A negative index and an unmanaged
        // (cast) array take the op.
        if op != "bindpos"
            && pos >= 0
            && let Some((_, attrs)) = crate::value::value_buf::buf_target(target)
            && crate::value::value_buf::set_buf_elem(&attrs, pos as usize, &value).is_some()
        {
            return Some(Ok(value));
        }
        // An object element (`CArray[Str]`, `CArray[Pointer]`) of a CArray that
        // holds references: what `nqp::bindpos` ends at, without looking the
        // op up by name for every element.
        if op == "bindpos"
            && pos >= 0
            && let Some(attrs) = crate::runtime::carray_ref::ref_attrs(target)
        {
            return Some(self.types.carray_ref_bind(&attrs, pos, value));
        }
        Some(self.dispatch_nqp_op(op, &[target.clone(), Value::int(pos), value]))
    }
}


impl crate::runtime::type_state::TypeState {
    /// Whether `.new` of `class` resolves to the pinned `CArray` class's own
    /// candidates.
    // Cost: O(m + a), m = the class's MRO, a = candidates checked.
    fn runs_pinned_carray_new(&mut self, class: Symbol) -> bool {
        let new = crate::sym!("new");
        let mro = self.class_mro(class.as_str());
        let registry = self.registry();
        let owned = mro
            .iter()
            .find_map(|cn| Some((*cn, registry.user_method_overloads_sym(*cn, new)?)));
        owned.is_some_and(|(owner, candidates)| {
            owner.as_str() == CARRAY_CLASS
                && candidates.iter().all(|def| {
                    def.source_file
                        .as_deref()
                        .is_some_and(is_pinned_nativecall_types_source)
                })
        })
    }

    /// Which typed `CArray` role of the pinned `Types.rakumod` the class
    /// `class` takes every candidate of its own `method` from. `None` when the
    /// class declares no such method, or any candidate comes from elsewhere.
    // Cost: O(a), a = the class's candidates of `method`.
    fn typed_carray_role_of(&self, class: Symbol, method: Symbol) -> Option<TypedCArrayRole> {
        let overloads = self.registry().user_method_overloads_sym(class, method)?;
        let mut kind = None;
        for def in overloads.iter() {
            let this = TypedCArrayRole::of_role_name(def.role_origin.as_deref()?)?;
            if kind.is_some_and(|k| k != this) {
                return None;
            }
            if !is_pinned_nativecall_types_source(def.source_file.as_deref()?) {
                return None;
            }
            kind = Some(this);
        }
        kind
    }
}

#[cfg(test)]
mod tests {
    use super::{PINNED_NATIVECALL_TYPES_HASH, fnv1a64};

    /// The pin is a review, not a computation: when this fails, re-read the
    /// typed roles' `AT-POS` against ADR-22471 D2 before updating it.
    #[test]
    fn the_types_pin_matches_the_shipped_file() {
        let shipped = include_bytes!("../../modules/Rakudo-Core/lib/NativeCall/Types.rakumod");
        assert_eq!(
            fnv1a64(shipped),
            PINNED_NATIVECALL_TYPES_HASH,
            "NativeCall/Types.rakumod changed: review its typed CArray roles' AT-POS \
             (ADR-22471 D2) and update PINNED_NATIVECALL_TYPES_HASH"
        );
    }
}
