//! A typed `CArray` built and filled by a specialized body (ADR-22989):
//! `CArray[Str].new` and `$array[$i] = v`, each as the frame's own intrinsic
//! makes it (`nativecall_intrinsic`), and the `.list` a loop's source goes
//! through. A native binding's wrapper turns a list into a `CArray` this way
//! on every call (ML::TriesWithFrequencies' `word-array`).

use super::vm_spec_body::SOp;
use super::vm_spec_body_make::MakeScope;
use super::vm_spec_body_shape::local_index;
use super::vm_spec_exec::{SpecRun, SpecStack};
use super::vm_spec_run::SpecStores;
use super::*;
use crate::symbol::Symbol;

/// The most ops `C[T].new` compiles to: two names behind their import
/// probes, the parameterizing op, the operator's import probe, the subscript
/// and the call.
const MAX_CTOR_OPS: usize = 8;

/// The compiled op of body op `at` when a construction, a store or a
/// `.list` of this module starts there, and the body ops it stands for.
// Cost: O(1).
pub(super) fn carray_op(
    body: &CompiledCode,
    at: usize,
    sc: &MakeScope<'_>,
) -> Option<(SOp, usize)> {
    match body.ops.get(at)? {
        OpCode::LexImportCall { .. } | OpCode::GetBareWord(..) | OpCode::GetGlobal(..) => {
            let Some(width) = typed_ctor_width(body, at) else {
                return type_term(body, at);
            };
            let at = u16::try_from(at).ok()?;
            let len = u8::try_from(width).ok()?;
            Some((SOp::CArrayNew { at, len }, width))
        }
        OpCode::IndexAssignLocal {
            slot,
            is_positional: true,
            index_first: true,
            concat_append: false,
            element_share: false,
            ..
        } if body
            .locals
            .get(*slot as usize)
            .is_some_and(|name| super::vm_spec_body_shape::plain_scalar_name(name)) =>
        {
            Some((SOp::CArrayStore(local_index(sc.declared, *slot)?), 1))
        }
        OpCode::GetShadowableTerm { .. } => Some((SOp::KeywordTerm(u16::try_from(at).ok()?), 1)),
        OpCode::TypeNameSubscript {
            name_idx: Some(name),
            ..
        } if body.const_sym(*name) == crate::sym!("CArray") => {
            Some((SOp::CArrayNewOf, new_of_width(body, at)?))
        }
        // `for @l.list.kv`: the List itself, whose `.kv` the loop runs over.
        OpCode::ConsumeReifiedSeq => {
            let is_list = matches!(
                body.ops.get(at + 1)?,
                OpCode::CallMethodMut {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                    named_spec_idx: None,
                    ..
                } | OpCode::CallMethod {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                } if body.const_sym(*name_idx) == crate::sym!("list")
            );
            (is_list && super::vm_spec_body_loop::for_loop_shape(body, at + 2).is_some())
                .then_some((SOp::PlainList, 2))
        }
        _ => None,
    }
}

/// A sigilless term read at body op `at`.
// Cost: O(1).
fn type_term(body: &CompiledCode, at: usize) -> Option<(SOp, usize)> {
    match body.ops.get(at)? {
        OpCode::GetGlobal(name, _)
            if body
                .const_sym(*name)
                .with_str(super::vm_smartmatch_type_lane::is_term_name) =>
        {
            Some((SOp::TermType(*name), 1))
        }
        _ => None,
    }
}

/// The ops of a `[$type].new` whose subscript starts at body op `at`.
// Cost: O(1).
fn new_of_width(body: &CompiledCode, at: usize) -> Option<usize> {
    let probe = matches!(
        body.ops.get(at + 1)?,
        OpCode::LexImportBuiltinOp { name_idx, .. }
            if body.const_sym(*name_idx).as_str() == "postcircumfix:<[ ]>"
    );
    let subscript = at + 1 + usize::from(probe);
    match body.ops.get(subscript..subscript + 2)? {
        [
            OpCode::IndexInvocantRef {
                is_positional: true,
                vivify: false,
                ..
            },
            OpCode::CallMethod {
                name_idx,
                arity: 0,
                modifier_idx: None,
                quoted: false,
                arg_sources_idx: None,
            },
        ] if body.const_sym(*name_idx) == crate::symbol::wk::new_method() => {
            Some(subscript + 2 - at)
        }
        _ => None,
    }
}

/// The ops of a `C[T].new` that starts at body op `at`, both names bare
/// types.
// Cost: O(1).
fn typed_ctor_width(body: &CompiledCode, at: usize) -> Option<usize> {
    let window = body.ops.get(at..body.ops.len().min(at + MAX_CTOR_OPS))?;
    let subscript = window.iter().position(|op| {
        matches!(
            op,
            OpCode::IndexInvocantRef {
                is_positional: true,
                vivify: false,
                ..
            }
        )
    })?;
    let is_new = matches!(
        window.get(subscript + 1)?,
        OpCode::CallMethod {
            name_idx,
            arity: 0,
            modifier_idx: None,
            quoted: false,
            arg_sources_idx: None,
        } if body.const_sym(*name_idx) == crate::symbol::wk::new_method()
    );
    (is_new && super::vm_smartmatch_type_lane::is_type_subscript(body, window.get(..=subscript)?))
        .then_some(subscript + 2)
}

impl Interpreter {
    /// `C[T].new` of the `len` body ops from `at`, for a parameterization of
    /// `CArray` an earlier evaluation built and a `new` that is the pinned
    /// class's own: it runs no user code.
    // Cost: the type's name probes plus the allocation.
    pub(super) fn spec_carray_new(
        &mut self,
        body: &CompiledCode,
        stack: &mut SpecStack,
        (at, len): (u16, u8),
    ) -> Option<()> {
        let at = usize::from(at);
        // Past the subscript: the call is the last op.
        let end = at + usize::from(len) - 1;
        let class = self.smartmatch_rhs_type(body, at, end)?;
        let array = self.try_carray_new_intrinsic(&class)?.ok()?;
        stack.push(array)
    }

    /// What the sigilless term `name` of `body` holds, when it is a type
    /// object.
    // Cost: O(1) expected, as `global_type_term`.
    pub(super) fn type_term_value(&self, body: &CompiledCode, name: u32) -> Option<Value> {
        super::vm_smartmatch_type_lane::global_type_term(self, body, name)
    }

    /// `C[$type].new` (the class and the element type on the stack), under
    /// the conditions of [`Self::spec_carray_new`].
    // Cost: O(1) expected plus the allocation.
    pub(super) fn spec_carray_new_of(&mut self, stack: &mut SpecStack) -> Option<()> {
        let [class, of] = stack.top(2)? else {
            return None;
        };
        let class = self.smartmatch_rhs_parameterized_type(class, of)?;
        let array = self.try_carray_new_intrinsic(&class)?.ok()?;
        stack.pop()?;
        stack.set_top(array)
    }

    /// `$array[$i] = v` (index, value on the stack) into the typed `CArray`
    /// the body's own `my` holds, leaving the stored value. The CArray may
    /// be the caller's, so this is an effect: buffered stores are committed
    /// first. A value that needs a coercion is the frame's.
    // Cost: O(1) expected.
    pub(super) fn spec_carray_store(
        &mut self,
        run: &SpecRun<'_>,
        array: &Value,
        stack: &mut SpecStack,
        (stores, effected): (&mut SpecStores, &mut bool),
    ) -> Option<()> {
        array.plain_instance_class()?;
        let [index, val] = stack.top(2)? else {
            return None;
        };
        if index.as_int()? < 0
            || val.is_any_pair_value()
            || val.is_boot_scalar_box()
            || val.is_proxy_value()
        {
            return None;
        }
        if !*effected && !self.commit_spec_stores(run.body, run.receiver, stores) {
            return None;
        }
        *effected = true;
        let stored = self.try_carray_store_intrinsic(array, index, val)?.ok()?;
        stack.pop()?;
        stack.set_top(stored)
    }

    /// What a loop over `.list` of `list` runs over, for a plain Array or List
    /// and a `list` no user changed: the same elements, out of the item that a
    /// call or an element answered them in.
    // Cost: O(1) expected.
    pub(super) fn spec_plain_list(&mut self, list: &Value) -> Option<Value> {
        let method: Symbol = crate::sym!("list");
        (super::vm_spec_loop_source::is_plain_array(list)
            && !self.types.wrap_chains_may_reach(list)
            && !self.native_lever_a_user_override_sym(list, method))
        .then(|| list.clone().deitemize_element())
    }
}
