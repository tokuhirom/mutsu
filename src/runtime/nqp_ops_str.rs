//! The `nqp::` string and hash primitives.
//!
//! Third link in the pure-value chain (`nqp_ops` → `nqp_ops_process` →
//! `nqp_ops_text` → here), split for the 500-line limit.
//!
//! Every string op is **grapheme-indexed**, as MoarVM's are, and is the
//! same routine as the matching `Str` method (`builtins::str_prim`,
//! ADR-0117): nqp's `substr`, `index` and `chars` all count the same units,
//! and nqp code mixes them freely
//! (`nqp::substr($s, 0, nqp::index($s, $needle))`).

use super::*;

fn sarg(args: &[Value], i: usize) -> String {
    args.get(i).map(|v| v.to_string_value()).unwrap_or_default()
}

/// A string operand as a `Str` value: a `Str` argument is shared (its
/// payload may be referenced as a strand, ADR-0120), anything else is
/// stringified.
fn str_operand(args: &[Value], i: usize) -> Value {
    match args.get(i) {
        Some(v) if v.is_str_value() => v.clone(),
        _ => Value::str(sarg(args, i)),
    }
}

fn iarg(args: &[Value], i: usize) -> i64 {
    args.get(i).map(crate::runtime::to_int).unwrap_or(0)
}

impl Interpreter {
    /// Try a string / hash `nqp::` op. `None` means "not an op this table
    /// knows"; the caller then raises the unsupported-op error.
    pub(crate) fn call_nqp_op_str(
        &mut self,
        op: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        use crate::builtins::str_prim::{self, Fold};
        Some(match op {
            // Every string op below is the SAME routine the matching `Str`
            // method uses (`builtins::str_prim`, ADR-0117): positions are
            // graphemes, as in MoarVM, never codepoints.
            // nqp::substr($s, $from, $want?).
            // Cost: O(k) amortized, k = graphemes returned.
            "substr" => str_prim::nqp_substr(
                args.first().unwrap_or(&Value::NIL),
                iarg(args, 1),
                (args.len() > 2).then(|| iarg(args, 2)),
            ),
            // Cost: see str_prim::concat (O(1) as strands, O(n1 + n2) flat).
            "concat" => Ok(str_prim::concat(
                str_operand(args, 0),
                args.get(1).unwrap_or(&Value::NIL),
            )),
            // nqp::index / rindex return **-1** when the needle is absent,
            // where Raku's `index` returns Nil. nqp code branches on exactly
            // that, so the -1 is the contract, not a placeholder.
            // Cost: O((n - from) * m), n = graphemes of haystack, m = chars of needle.
            "index" | "indexic" | "indexim" | "indexicim" => {
                let fold = match op {
                    "indexic" => Fold::Case,
                    "indexim" => Fold::Mark,
                    "indexicim" => Fold::CaseMark,
                    _ => Fold::Exact,
                };
                Ok(Value::int(str_prim::nqp_index_value(
                    args.first().unwrap_or(&Value::NIL),
                    args.get(1).unwrap_or(&Value::NIL),
                    iarg(args, 2),
                    fold,
                )))
            }
            // Cost: O((from - p) * m), p = the hit, m = chars of needle.
            "rindex" => str_prim::nqp_rindex(
                args.first().unwrap_or(&Value::NIL),
                &sarg(args, 1),
                (args.len() > 2).then(|| iarg(args, 2)),
            )
            .map(Value::int),
            // Cost: O(n), n = chars of $s.
            "flip" => Ok(str_prim::flip(&sarg(args, 0))),
            // Cost: O(n), n = chars of $s.
            "uc" => Ok(Value::str(crate::builtins::unicode::grapheme_uppercase(
                &sarg(args, 0),
            ))),
            // Cost: O(n), n = chars of $s.
            "lc" => Ok(Value::str(crate::builtins::unicode::grapheme_lowercase(
                &sarg(args, 0),
            ))),
            // Cost: O(n), n = chars of $s (one repeat strand, ADR-0120; see
            // str_prim::repeat).
            "x" => {
                let n = iarg(args, 1);
                if n < 0 {
                    return Some(Err(RuntimeError::new(format!(
                        "Repeat count ({n}) cannot be negative"
                    ))));
                }
                str_prim::repeat(&str_operand(args, 0), n as usize)
            }

            // -- hash primitives --
            // These mutate the hash IN PLACE, through the shared `Gc`, because
            // that is what nqp callers assume: `abbrev` reaches for a Map's
            // storage once and then builds it with bindkey/deletekey, expecting
            // the Map it already holds to reflect every write.
            // Cost: O(m) average, m = chars of the key.
            "bindkey" | "deletekey" => {
                let target = args.first().cloned().unwrap_or(Value::NIL);
                let target = crate::runtime::types::unwrap_varref_value(target);
                let key = sarg(args, 1);
                let ValueView::Hash(hash) = target.view() else {
                    return Some(Err(RuntimeError::new(format!(
                        "nqp::{op}: expected a hash"
                    ))));
                };
                let val = args.get(2).cloned().unwrap_or(Value::NIL);
                // SAFETY: audited aliased in-place container write (see
                // value::gc_contents_mut and docs/gc-contents-mut-inventory.md)
                // — no borrow into the hash is live across the write.
                let data = unsafe { crate::value::gc_contents_mut(&hash) };
                if op == "bindkey" {
                    data.map.insert(key, val.clone());
                    Ok(val)
                } else {
                    Ok(data.map.remove(&key).unwrap_or(Value::NIL))
                }
            }
            // Cost: O(m) average, m = chars of the key.
            "existskey" => {
                let target = crate::runtime::types::unwrap_varref_value(
                    args.first().cloned().unwrap_or(Value::NIL),
                );
                let key = sarg(args, 1);
                let yes = match target.view() {
                    ValueView::Hash(map) => map.get(&key).is_some(),
                    _ => false,
                };
                Ok(Value::int(yes as i64))
            }

            // nqp::clone($x) — a shallow copy that does not share the
            // original's container, so mutating the copy leaves the original
            // alone (nqp's `clone`, not Raku's `.clone` method dispatch).
            // `clone_nd` is the no-decontainerize sibling; operands are
            // already decontainerized once at the `call_nqp_op` boundary, so
            // it shares this implementation (see `nqp_ops.rs`).
            // Cost: O(e) for an array/hash, e = elements; O(1) otherwise.
            // `clone_nd` copies a Scalar container with what it holds.
            "clone_nd"
                if let Some(ValueView::ContainerRef(cell)) = args.first().map(Value::view) =>
            {
                // The copy keeps the container's whole constraint (its `of`
                // type and the attribute's `where` clause): a store into it
                // is checked like a store into the original.
                let copy = crate::gc::Gc::new(crate::value::ContainerCell::new(cell.load()));
                match (
                    crate::value::lookup_cell_constraint(&cell),
                    crate::value::lookup_container_constraint(&cell),
                ) {
                    (Some(c), _) if c.where_check.is_some() => {
                        crate::value::register_container_where(
                            &copy,
                            &c.ty,
                            c.where_check.as_deref().cloned().expect("where_check"),
                        );
                    }
                    (_, Some(ty)) => crate::value::register_container_constraint(&copy, &ty),
                    _ => {}
                }
                // A `Nil` stored into the copy resets it to what the original
                // resets to (its `is default`, else its `of` type object).
                if cell.default_value().is_some()
                    || crate::value::lookup_container_constraint(&cell).is_some()
                {
                    let reset = self.cell_nil_reset_value(&cell);
                    copy.set_default(reset);
                }
                Ok(Value::container_ref(copy))
            }
            "clone" | "clone_nd" => {
                let v = crate::runtime::types::unwrap_varref_value(
                    args.first().cloned().unwrap_or(Value::NIL),
                );
                // An object is copied by the native `Mu.clone` (never a user
                // `clone` method: nqp::clone is below the method layer), an
                // array by the same copy `.clone` makes (ADR-0118). This used
                // to hand back the SAME instance, sharing its attributes.
                if matches!(v.view(), ValueView::Instance { .. })
                    && let Some(r) = self.native_instance_clone_value(&v, &[])
                {
                    // An `IterationBuffer` clone owns a copy of the elements:
                    // the instance copy alone shares the storage node, so a
                    // push onto the clone showed in the original.
                    if let Ok(clone) = &r
                        && crate::runtime::nqp_ops_list::is_iteration_buffer(clone)
                        && let ValueView::Instance { attributes, .. } = clone.view()
                    {
                        // Read the elements first: the map guard must be gone
                        // before the attribute is written.
                        let copied: Option<Vec<Value>> = {
                            let map = attributes.as_map();
                            map.get(crate::runtime::nqp_ops_list::iteration_buffer_items_key())
                                .and_then(|a| match a.view() {
                                    ValueView::Array(data, _) => Some(data.to_vec()),
                                    _ => None,
                                })
                        };
                        if let Some(items) = copied {
                            attributes.insert(
                                crate::runtime::nqp_ops_list::iteration_buffer_items_key(),
                                Value::real_array(items),
                            );
                        }
                    }
                    return Some(r);
                }
                // A code object is a distinct copy that shares the original's
                // body, `state` scope and `FIRST` flag (rakudo's clone shares
                // `$!do`); one with roles mixed in also gets its own attribute
                // slots, so a `$!phasers` / `$!do` bind on the copy stays the
                // copy's (ParaSeq's `BlockMapper` rewires a copy per batch).
                if let Some(copy) = Self::nqp_clone_code(&v) {
                    return Some(Ok(copy));
                }
                // A raw VMArray/VMHash copies into a fresh raw object of the
                // same kind (ADR-12666).
                if v.is_vm_collection() || v.is_iteration_buffer_view() {
                    return Some(Ok(match v.view() {
                        ValueView::Array(items, _) if v.is_iteration_buffer_view() => {
                            Value::iteration_buffer_view(crate::gc::Gc::new((**items).clone()))
                        }
                        ValueView::Array(items, _) => {
                            Value::vm_array_from_gc(crate::gc::Gc::new((**items).clone()))
                        }
                        ValueView::Hash(map) => Value::vm_hash((**map).clone()),
                        _ => v.clone(),
                    }));
                }
                // A VMArray (native `array[int]` included) stays one: the copy
                // keeps the container metadata the positional ops look at.
                if let ValueView::Array(items, kind) = v.view() {
                    return Some(Ok(Value::array_with_kind(
                        crate::gc::Gc::new((**items).clone()),
                        kind,
                    )));
                }
                Ok(match v.view() {
                    // The copy keeps the hash's element/key type (`Hash[Int:D]`),
                    // as the array copy above keeps its own.
                    ValueView::Hash(map) => Value::hash_with_data(crate::gc::Gc::new((**map).clone())),
                    _ => v.clone(),
                })
            }

            // The ordered-string / unsigned / ignore-mark comparisons and the
            // string bit ops live in their own module (#11491).
            // Cost: O(n1 + n2) at worst (each op states its own).
            _ if let Some(result) = super::nqp_ops_compare::call_nqp_compare_op(op, args) => result,
            // The #11495 string ops: case mapping, positional variants, sprintf,
            // encodings (`nqp_ops_string.rs`).
            // Cost: O(1) to O(n) (each op states its own).
            _ if let Some(result) = self.call_nqp_string_op(op, args) => result,

            _ => return self.call_nqp_op_list(op, args),
        })
    }
}

impl Interpreter {
    /// `nqp::clone` of a code object: [`repr_clone`] of the code, and for a
    /// code object with roles mixed in, a mixin over that copy with its own
    /// attribute slots (`MixinOverrides::repr_clone`). `None` when `v` is no
    /// code object.
    ///
    /// [`repr_clone`]: crate::builtins::method_table::code::repr_clone
    // Cost: O(a), a = attribute slots of the mixin (O(1) for plain code).
    fn nqp_clone_code(v: &Value) -> Option<Value> {
        match v.view() {
            ValueView::Sub(data) => Some(crate::builtins::method_table::code::repr_clone(&data)),
            ValueView::Mixin(inner, mixins) => {
                let ValueView::Sub(data) = inner.view() else {
                    return None;
                };
                Some(Value::mixin_with_state(
                    crate::builtins::method_table::code::repr_clone(&data),
                    mixins.repr_clone(),
                ))
            }
            _ => None,
        }
    }
}
