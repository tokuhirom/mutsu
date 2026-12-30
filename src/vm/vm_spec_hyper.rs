//! `@a>>.name` in a compiled body (ADR-22989) for a pure method of plain
//! scalars, or a user method of that name that only computes a value from its
//! object: the frame's own per-element call, without its preamble for
//! elements that are lists or stepped in place.

use super::vm_spec_exec::SpecRun;
use super::vm_spec_leaf_call::{Leaf, leaf_callee};
use super::vm_spec_map_shape::{after_containerize, plain_call};
use super::vm_spec_ops::SOp;
use super::vm_spec_run::SpecStores;
use super::*;

/// The method a hyper call's name constant names, and whether the compiler
/// asked for the elements' containers (`list_item_cells.rs`), as it does when
/// the results are stored: `$x = @a>>.sign`.
// Cost: O(n), n = the name's length.
fn hyper_method_name(body: &CompiledCode, name_idx: u32) -> (&str, bool) {
    let raw = crate::vm::vm_value_helpers::const_str(body, name_idx);
    match raw.strip_prefix("__mutsu_cells:") {
        Some(method) => (method, true),
        None => (raw, false),
    }
}

/// The op for body op `at`, and the ops it covers, when it is a hyper call of a
/// method that only reads a scalar and answers one.
// Cost: O(1).
pub(super) fn hyper_shape(body: &CompiledCode, at: usize) -> Option<(SOp, usize)> {
    let OpCode::HyperMethodCall {
        name_idx,
        arity: 0,
        modifier_idx: None,
        quoted: false,
        arg_sources_idx: None,
        ..
    } = body.ops.get(at)?
    else {
        return None;
    };
    let name = hyper_method_name(body, *name_idx).0;
    if name == "WHICH"
        && let Some(OpCode::LoadConst(c)) = body.ops.get(at + 1)
        && body.constants.get(*c as usize)?.is_str_value()
    {
        let call = after_containerize(body, at + 2);
        if plain_call(body, call, 1) == Some(crate::sym!("join")) {
            return Some((SOp::WhichJoin(*c), call + 1 - at));
        }
    }
    matches!(
        name,
        "sign" | "abs" | "WHICH" | "Str" | "Num" | "Int" | "floor" | "ceiling"
    )
    .then_some((SOp::HyperScalar(*name_idx), 1))
}

impl Interpreter {
    /// `v` as infix `~` joins it, when that runs no code: a string, an Int
    /// or a Num as it is, and an `ObjAt` (`.WHICH`) as its identity text
    /// (`coerce_stringy_operand`).
    // Cost: O(1), plus the text of an `ObjAt`.
    pub(super) fn spec_concat_operand(&mut self, v: &Value) -> Option<Value> {
        if super::vm_coerce_concat_ops::plain_concat_operand(v) {
            return Some(v.clone());
        }
        let class = v.as_instance()?.class_name;
        if !crate::sym_in!(class, "ObjAt" | "ValueObjAt")
            || self.has_user_method_sym(class.as_str(), crate::sym!("Stringy"))
            || self.has_user_method_sym(class.as_str(), crate::sym!("Str"))
        {
            return None;
        }
        crate::builtins::method_table::objat_str(v)
    }

    /// `list>>.WHICH.join(c)`, `c` the constant `separator`, over a flat list
    /// of plain numbers and strings: what the identities' text joins to, when
    /// every method on the way is the built-in one. `None`, having changed
    /// nothing, for any other list.
    // Cost: O(t), t = bytes of the text.
    #[inline(never)]
    pub(super) fn spec_which_join(
        &mut self,
        body: &CompiledCode,
        separator: u32,
        list: &Value,
    ) -> Option<Value> {
        let separator = body.constants.get(separator as usize)?.as_str()?;
        let list = list.deref_container().into_descalarized();
        let ValueView::Array(source, _) = list.view() else {
            return None;
        };
        let items = super::vm_list_assign_contents::private_source(&source);
        if items.is_lazy() || items.composition.is_composed() {
            return None;
        }
        let (which, text) = (crate::sym!("WHICH"), crate::sym!("Str"));
        if ["ObjAt", "ValueObjAt"]
            .into_iter()
            .any(|class| self.has_user_method_sym(class, text))
            || self.types.wrap_chains_may_reach(&list)
            || self.native_lever_a_user_override_sym(&list, crate::sym!("join"))
        {
            return None;
        }
        let mut out = String::new();
        let mut asked = None;
        for (i, item) in items.iter().enumerate() {
            let item = item.deref_container();
            let ty = item.builtin_scalar_type()?;
            // Whose `WHICH` it is depends on the type alone.
            if asked != Some(ty) {
                if self.types.wrap_chains_may_reach(&item)
                    || self.native_lever_a_user_override_sym(&item, which)
                {
                    return None;
                }
                asked = Some(ty);
            }
            if i > 0 {
                out.push_str(separator);
            }
            if !crate::builtins::methods_0arg::which::push_scalar_which(&item, &mut out) {
                return None;
            }
        }
        Some(Value::str(crate::ucd::normalize::nfc(out)))
    }

    /// `T.WHICH` for a built-in type object.
    // Cost: O(1) hash probes and the native method.
    pub(super) fn spec_builtin_type_which(&mut self, v: &Value) -> Option<Value> {
        let which = crate::sym!("WHICH");
        let ty = v.package_symbol()?;
        if self.types.has_class(ty.as_str())
            || self.types.wrap_chains_may_reach(v)
            || self.native_lever_a_user_override_sym(v, which)
        {
            return None;
        }
        self.try_native_method(v, which, &[])?.ok()
    }

    /// `list>>.method` over plain scalars and objects whose own `method` is a
    /// pure leaf (`spec_leaf_call`). `None`, having changed nothing, for any
    /// other list or element, a warning or an error: the methods are pure, so
    /// the frame runs the whole call again.
    // Cost: O(n) method calls, n = elements.
    #[inline(never)]
    pub(super) fn spec_hyper_scalar(
        &mut self,
        run: &SpecRun<'_>,
        name_idx: u32,
        list: &Value,
        stores: &SpecStores,
    ) -> Option<Value> {
        let (method, wants_cells) = hyper_method_name(run.body, name_idx);
        let method = if wants_cells {
            Symbol::intern(method)
        } else {
            run.body.const_sym(name_idx)
        };
        let list = list.deref_container().into_descalarized();
        let ValueView::Array(source, kind) = list.view() else {
            return None;
        };
        let items = super::vm_list_assign_contents::private_source(&source);
        if items.is_lazy() || items.composition.is_composed() {
            return None;
        }
        let mut out = Vec::with_capacity(items.len());
        for item in items.iter() {
            if item.is_proxy_value() {
                return None;
            }
            let item = item.deref_container();
            if let Some(class) = item.plain_instance_class() {
                // (An `Iterable` object is descended into, and an accessor
                // may hand out its attribute's container.)
                if wants_cells || item.is_iterable_instance() {
                    return None;
                }
                // The callee would miss the stores the body holds back.
                if run.held_back || stores.len > 0 {
                    return None;
                }
                // The plan the frame's own run of this call decided
                // (`try_internal_method_plan_call`), under its conditions.
                if self.types.find_method_on(class) || self.types.method_wrapped_on(class, method) {
                    return None;
                }
                self.refresh_method_caches_for_generation();
                let plan = self
                    .method_call_plan_lookup(&(class, method, Vec::new()))
                    .flatten()?;
                if !matches!(leaf_callee(&plan, true)?, Leaf::Pure) {
                    return None;
                }
                let (v, _) = self.spec_leaf_call(run, (&plan, method), &item, &[])?;
                if !v.is_inert_scalar_store_payload() || v.is_nil() {
                    return None;
                }
                out.push(v);
                continue;
            }
            if !super::vm_scalar_row_front::is_inert_scalar_receiver(&item)
                || self.types.wrap_chains_may_reach(&item)
                || self.native_lever_a_user_override_sym(&item, method)
            {
                return None;
            }
            out.push(self.try_native_method(&item, method, &[])?.ok()?);
        }
        let kind = if kind.is_real_array() {
            crate::value::ArrayKind::Array
        } else {
            crate::value::ArrayKind::List
        };
        Some(Value::array_with_kind(
            crate::gc::Gc::new(crate::value::ArrayData::new(out)),
            kind,
        ))
    }
}
