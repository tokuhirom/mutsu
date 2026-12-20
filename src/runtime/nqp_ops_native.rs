//! The `nqp::` ops for native (unsigned / num) boxes, native element
//! references and code-object bookkeeping.
//!
//! Last link of the chained `nqp::` tables (`... -> nqp_ops_list -> here`).
//! These are the non-FFI ops that rakudo's `NativeCall.rakumod` and
//! `NativeCall/Types.rakumod` use (ADR-11203, #11206): `unbox_n`/`unbox_u` and
//! `atpos_u`/`bindpos_u` for typed `CArray` element traffic, `atposref_{i,n,u}` for an
//! element's lvalue, and `setcodename`/`neverrepossess` for the routine body
//! NativeCall's backend-neutral path installs. The FFI ops themselves
//! (`nqp::buildnativecall` and kin, #11211) follow the Rakudo `p6*` ops
//! (`nqp_ops_p6.rs`) at the end of the chain, in `nativecall_nqp.rs`.

use super::*;
use crate::value::ValueView;
use num_bigint::BigInt as NumBigInt;

/// An operand with any argument-wrapper and container stripped: the `nqp::`
/// layer reads raw values (see `call_nqp_op`'s boundary note).
fn operand(args: &[Value], i: usize) -> Value {
    crate::runtime::types::unwrap_varref_value(args.get(i).cloned().unwrap_or(Value::NIL))
        .deref_container()
}

/// `$v` read as a native `uint64`: an `Int` of any size wraps modulo 2**64,
/// as MoarVM's unsigned unbox does (`-1` reads as `2**64 - 1`). A boxed Int
/// subclass contributes its native payload, as for `nqp::unbox_i`.
// Cost: O(1) for an Int that fits a machine word; O(d), d = digits of a BigInt.
pub(crate) fn uint64_value(v: &Value) -> Value {
    let wide = match v.view() {
        ValueView::Int(n) => NumBigInt::from(n),
        ValueView::BigInt(b) => NumBigInt::clone(&b),
        ValueView::Instance { attributes, .. } => {
            match attributes.as_map().get(crate::sym!("__mutsu_int_value")) {
                Some(payload) => payload.to_bigint(),
                None => NumBigInt::from(crate::runtime::to_int(v)),
            }
        }
        _ => NumBigInt::from(crate::runtime::to_int(v)),
    };
    let wrapped = crate::native_types::wrap_native_int("uint64", &wide);
    match i64::try_from(&wrapped) {
        Ok(n) => Value::int(n),
        Err(_) => Value::bigint(wrapped),
    }
}

impl Interpreter {
    /// Try a native-box / native-ref / code-object `nqp::` op. `None` means
    /// "not an op this table knows"; the caller then raises the loud
    /// unsupported-op error.
    pub(crate) fn call_nqp_op_native(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        Some(match op {
            // nqp::unbox_n($num): the native num inside a boxed `Num`. Like
            // MoarVM, only a Num unboxes to a num -- an `Int` is a different
            // REPR, and the caller is expected to coerce first.
            // Cost: O(1).
            "unbox_n" => {
                let v = operand(args, 0);
                if let Some(e) = crate::runtime::box_native::unbox_type_object_error(&v, "a num") {
                    return Some(Err(e));
                }
                // An object that boxes a num in an `is box_target` attribute.
                let v = self.unbox_native_through(&v).unwrap_or(v);
                match v.view() {
                    ValueView::Num(n) => Ok(Value::num(n)),
                    _ => Err(RuntimeError::new(format!(
                        "This type cannot unbox to a native number: P6opaque, {}",
                        crate::value::type_name::unbox_debug_name(&v)
                    ))),
                }
            }
            // nqp::unbox_u($int): the native `uint64` inside a boxed Int.
            // Cost: O(1) for a machine-word Int; O(d), d = digits of a BigInt.
            "unbox_u" => {
                let v = operand(args, 0);
                // MoarVM's P6opaque refuses a type object in its own words here.
                if let ValueView::Package(name) = v.view() {
                    return Some(Err(RuntimeError::new(format!(
                        "Cannot unbox a P6opaque ({}) type object",
                        crate::value::user_facing_type_name(name.as_str())
                    ))));
                }
                // An object that boxes a uint in an `is box_target` attribute.
                let v = self.unbox_native_through(&v).unwrap_or(v);
                if crate::runtime::nativecall::is_non_address_value(&v) {
                    return Some(Err(RuntimeError::new(format!(
                        "This type cannot unbox to a native integer: P6opaque, {}",
                        crate::value::type_name::unbox_debug_name(&v)
                    ))));
                }
                Ok(uint64_value(&v))
            }
            // nqp::atpos_u($list, $i): element `$i` read as a native `uint64`;
            // 0 past the end, as for `atpos_i`.
            // Cost: O(1) on an array and on a Buf (one element decoded at its own width).
            "atpos_u" => {
                let target = operand(args, 0);
                let idx = args.get(1).map(crate::runtime::to_int).unwrap_or(0);
                crate::runtime::nqp_backing::elem_at(&target, idx)
                    .map(|e| e.map_or(Value::int(0), |v| uint64_value(&v)))
            }
            // nqp::bindpos_u($list, $i, $u): store an unsigned element. A
            // Buf/CArray encodes it at its own width; a native array stores
            // the value read as a `uint64`.
            // Cost: O(1) amortized; O(i - e) when growing, i = index, e = elements.
            "bindpos_u" => {
                let target = operand(args, 0);
                let idx = args.get(1).map(crate::runtime::to_int).unwrap_or(0);
                let val = uint64_value(&operand(args, 2));
                if self.types.carray_bind_before_start(&target, idx) {
                    return Some(Ok(val));
                }
                crate::runtime::nqp_backing::bind_elem(op, &target, idx, val, Value::int(0))
            }
            // nqp::atposref_i / _n / _u($list, $i): an lvalue for element `$i`
            // -- the same container a `:=` bind to `@list[$i]` produces, so a
            // write through it lands in the list. An element of native storage
            // (a Buf, a CArray) has no slot to share, so it gets a native
            // reference that reads and writes the bytes (`IntPosRef` & co.).
            // Cost: O(1) for an element in range (promoted to a shared cell once).
            "atposref_i" | "atposref_n" | "atposref_u" | "atposref_s" => {
                let target = operand(args, 0);
                if crate::value::value_buf::buf_target(&target).is_some()
                    || crate::runtime::CArrayView::of(&target).is_some()
                {
                    // A Buf holds numbers; it has no str element to refer to.
                    if op == "atposref_s" {
                        return Some(Err(RuntimeError::new(
                            "nqp::atposref_s: a Buf has no str elements",
                        )));
                    }
                    let len = crate::runtime::nqp_ops_list::nqp_elems_len_of(&target).unwrap_or(0);
                    let idx = args.get(1).map(crate::runtime::to_int).unwrap_or(0);
                    return Some(
                        crate::runtime::nqp_backing::resolve_index(idx, len).map(|i| {
                            crate::runtime::native_pos_ref::native_pos_ref(
                                target,
                                i as i64,
                                crate::runtime::native_pos_ref::NativeRefKind::of_op(op),
                            )
                        }),
                    );
                }
                if let Some(inst) = target.as_instance() {
                    return Some(Err(
                        crate::runtime::nqp_repr_check::no_positional_operations(inst.class_name),
                    ));
                }
                let ValueView::Array(arr, _) = target.view() else {
                    return Some(Err(RuntimeError::new(format!(
                        "nqp::{op}: {} does not support positional references",
                        crate::value::type_name::value_type_name(&target)
                    ))));
                };
                let len = arr.len();
                let idx = args.get(1).map(crate::runtime::to_int).unwrap_or(0);
                // A native-element array (`nqp::list_i`, `my int @a`) answers
                // the same native reference a Buf does: an `IntPosRef` that
                // `nqp::iscont_i` recognizes and that reads and writes the
                // element through the storage (ADR-11553 §3.2).
                let native = arr.nqp_elem != crate::value::NqpElemKind::Object
                    || arr.has_native_backing()
                    || arr
                        .declared_type
                        .as_deref()
                        .is_some_and(|t| t.starts_with("array"));
                match crate::runtime::nqp_backing::resolve_index(idx, len) {
                    Ok(i) if native && op != "atposref_s" => {
                        Ok(crate::runtime::native_pos_ref::native_pos_ref(
                            target,
                            i as i64,
                            crate::runtime::native_pos_ref::NativeRefKind::of_op(op),
                        ))
                    }
                    Ok(i) => Ok(target.array_slot_ref(i, true).unwrap_or(Value::NIL)),
                    Err(e) => Err(e),
                }
            }
            // nqp::setcodename($code, $name): rename a code object in place,
            // the same write `Code.set_name` makes, so a routine whose `$!do`
            // is `$code` reports the new name too. Returns the code object.
            // Cost: as `Interpreter::rename_code`.
            "setcodename" => {
                let code = operand(args, 0);
                let name = args.get(1).map(|v| v.to_string_value()).unwrap_or_default();
                if self.rename_code(&code, &name) {
                    Ok(code)
                } else {
                    Err(RuntimeError::new(
                        "setcodename needs a code ref".to_string(),
                    ))
                }
            }
            // nqp::getcodename($code): the code object's name, which
            // `Code.name` also answers (one name holder, #11462) -- so a
            // `setcodename` on a routine's `$!do` reads back here.
            // Cost: as `Interpreter::code_name`.
            "getcodename" => {
                let code = operand(args, 0);
                match Interpreter::unwrap_callable_mixin(code).view() {
                    ValueView::Sub(data) => Ok(Value::str(self.code_name(&data).resolve())),
                    _ => Err(RuntimeError::new(
                        "getcodename requires a concrete code object".to_string(),
                    )),
                }
            }
            // nqp::freshcoderef($code): a new code object with the same body,
            // captures and name -- distinct from `$code` (not `eqaddr`), so
            // renaming or rebinding one leaves the other alone.
            // Cost: O(e), e = entries of the captured environment (a
            // copy-on-write clone).
            "freshcoderef" => {
                let code = operand(args, 0);
                match code.view() {
                    ValueView::Sub(data) => {
                        let mut fresh = (**data).clone();
                        // A fresh code object is its own routine: renaming or
                        // composing into it must leave `$code` alone.
                        fresh.routine_cell = fresh.routine_cell.forked();
                        Ok(Value::sub_value(crate::gc::Gc::new(fresh)))
                    }
                    _ => Err(RuntimeError::new(
                        "freshcoderef requires a code object".to_string(),
                    )),
                }
            }
            // nqp::markcodestatic($code): mark a code object as static for the
            // serialization context, so precompilation does not treat it as a
            // closure. mutsu does not serialize compiled code, so there is
            // nothing to mark; answers null, as Rakudo does.
            // Cost: O(1).
            "markcodestatic" => Ok(Value::NIL),
            // nqp::takeclosure($block): capture the block's outer lexicals as
            // they are now. A mutsu block value already is a closure over its
            // creation-time environment, so the block itself is the answer --
            // as Rakudo's `nqp::eqaddr($b, nqp::takeclosure($b))` also says.
            // Cost: O(1).
            "takeclosure" => Ok(operand(args, 0)),
            // nqp::setdebugtypename($type, $name): name a type for the VM's
            // debugging output only (`.^name` is unchanged). mutsu has no
            // separate debug name, so the type comes back untouched.
            // Cost: O(1).
            "setdebugtypename" => Ok(operand(args, 0)),
            // nqp::neverrepossess($obj): exempt an object from repossession by
            // a later serialization context. mutsu does not serialize compiled
            // modules, so there is nothing to exempt it from.
            // Cost: O(1).
            "neverrepossess" => Ok(operand(args, 0)),
            // The coercion / conversion / value-test ops (`nqp_ops_coerce.rs`),
            // then the FFI ops (`nativecall_nqp.rs`).
            _ => return self.call_nqp_op_coerce(op, args),
        })
    }
}
