//! Value adverbs (`:v`/`:k`/`:p`/`:kv`, their negated forms, and the
//! dynamic-`:$delete` twins) on a multidim (`;`-separated) subscript.
//!
//! Split out of `builtins_multidim_ops`, which keeps the shared index
//! resolution, miss-shape rules and local-slot writeback these handlers call.

use super::*;
use crate::value::ArrayKind;

use super::builtins_multidim::{
    has_multi_indices, leaf_key_tuple, make_key_tuple, multidim_collect_leaves, negated_adverb_value, negated_adverb_value_in_slice, pair_leaf_value, plain_leaf_value,
    multidim_delete, multidim_delete_leaves, multidim_index_with_hole,
};
use super::builtins_multidim_ops::{MultidimExtras, multidim_empty_list, multidim_missing_result};

impl Interpreter {
    /// Handle subscript adverbs (:kv, :k, :v, :p, etc.) on multidim index.
    /// Args: [target_array, adverb_name, dim0, dim1, dim2, ...]
    pub(super) fn builtin_multidim_subscript_adverb(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 3 {
            return Err(RuntimeError::new(
                "__mutsu_multidim_subscript_adverb expects target, adverb, and indices",
            ));
        }
        let extras = MultidimExtras::of(&args[2..]);
        let listed = self.one_item_level(&args[0], &extras);
        let target = listed.as_ref().unwrap_or(&args[0]);
        let adverb = extras.conditional(args[1].to_string_value());
        let raw_indices = extras.dims;
        let indices = self.resolve_multidim_indices(target, raw_indices)?;
        super::builtins_multidim_ops::refuse_text_index(target, &indices)?;

        // A shaped hash (#19283) is keyed by the key list, or a prefix of one.
        let shape = adverb.strip_prefix("not-").unwrap_or(&adverb);
        if matches!(shape, "k" | "v" | "kv" | "p")
            && has_multi_indices(&indices)
            && let Some(answer) = self.shaped_hash_subscript_op(
                target,
                &indices,
                crate::runtime::methods_shaped_hash::PrefixOp::Read(&adverb),
            )?
        {
            return Ok(answer);
        }
        if matches!(adverb.as_str(), "k" | "v" | "kv" | "p")
            && !has_multi_indices(&indices)
            && let Some(answer) = self.shaped_hash_adverb_read(target, &indices, &adverb)?
        {
            return Ok(answer);
        }

        // Check if we need multi-result mode
        if has_multi_indices(&indices) {
            return self.multidim_subscript_adverb_multi(target, &adverb, &indices);
        }

        let (value, is_hole) = multidim_index_with_hole(target, &indices);
        let key = make_key_tuple(&indices);
        // Canonical hole predicate (ADR-0049 §1.6/§4 slice 5): a leaf
        // "exists" only if it is neither a missing Hash key (`Nil`) nor an
        // Array hole per `ArrayData::hole_at`.
        let exists = !value.is_nil() && !is_hole;

        // A missing leaf (`!exists`) reports differently depending on WHICH
        // kind of "missing" it is, and on the adverb -- see
        // `multidim_missing_result`'s doc comment for the full rule and its
        // `raku`/roast evidence.
        //
        // The negated forms (`:!v`/`:!k`/`:!p`/`:!kv`) are a genuine Rakudo
        // multidim quirk, also verified directly: unlike the single-dimension
        // form (where each negated adverb keeps its own key/pair/kv shape and
        // only suppresses the *suppression*, e.g. `:!k` on a hole still
        // reports the key), real Rakudo's multidim `[;]` postcircumfix
        // collapses ALL FOUR negated adverbs to plain value access --
        // `@a[i;j]:!k` and `@a[i;j]:!p` both answer the same raw value
        // `:!v` would, never the key or a pair, for both a filled slot and a
        // hole.
        match adverb.as_str() {
            "k" => Ok(if exists {
                key
            } else {
                multidim_missing_result()
            }),
            "kv" => {
                if exists {
                    let v = plain_leaf_value(target, value);
                    Ok(Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(vec![key, v])),
                        ArrayKind::List,
                    ))
                } else {
                    Ok(multidim_empty_list())
                }
            }
            "p" => {
                if exists {
                    let v = pair_leaf_value(target, value);
                    Ok(Value::value_pair(key, v))
                } else {
                    Ok(multidim_missing_result())
                }
            }
            "v" => {
                if exists {
                    Ok(plain_leaf_value(target, value))
                } else {
                    Ok(multidim_missing_result())
                }
            }
            "not-k" | "not-kv" | "not-p" | "not-v" => Ok(negated_adverb_value(target, value)),
            _ => Ok(value),
        }
    }

    /// Multi-result adverb handler for Whatever/list indices.
    fn multidim_subscript_adverb_multi(
        &mut self,
        target: &Value,
        adverb: &str,
        indices: &[Value],
    ) -> Result<Value, RuntimeError> {
        let leaves = multidim_collect_leaves(self, target, indices)?;

        let mut out = Vec::new();
        for (path, value, is_hole) in leaves {
            // Canonical hole predicate (ADR-0049 §1.6/§4 slice 5): a leaf
            // "exists" only if it is neither a missing Hash key (`Nil`) nor
            // an Array hole per `ArrayData::hole_at`.
            let exists = !value.is_nil() && !is_hole;
            let key = leaf_key_tuple(path);
            match adverb {
                "k" => {
                    if exists {
                        out.push(key);
                    }
                }
                "kv" => {
                    if exists {
                        out.push(key);
                        out.push(plain_leaf_value(target, value));
                    }
                }
                "p" => {
                    if exists {
                        out.push(Value::value_pair(key, pair_leaf_value(target, value)));
                    }
                }
                "v" => {
                    if exists {
                        out.push(plain_leaf_value(target, value));
                    }
                }
                // Self-consistency with `builtin_multidim_subscript_adverb`'s
                // single-coordinate form above (raku itself has no oracle for
                // this Whatever/list-index combination -- it throws X::NYI --
                // so the two mutsu code paths must at least agree with each
                // other): a negated adverb keeps every leaf, filled or hole,
                // reported as the raw value, never the key or a pair.
                "not-k" | "not-kv" | "not-p" | "not-v" => {
                    out.push(negated_adverb_value_in_slice(target, value));
                }
                _ => out.push(value),
            }
        }
        Ok(Value::array(out))
    }

    /// Handle :kv/:k/:v/:p with dynamic :$delete on multidim index.
    /// Args: [target, adverb_name, delete_flag, dim0, dim1, ...]
    pub(super) fn builtin_multidim_subscript_adverb_dyn(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 4 {
            return Err(RuntimeError::new(
                "__mutsu_multidim_subscript_adverb_dyn expects a target, adverb, delete, and indices",
            ));
        }
        let extras = MultidimExtras::of(&args[3..]);
        let adverb = extras.conditional(args[1].to_string_value());
        let do_delete = args[2].truthy();
        let raw_indices = extras.dims.to_vec();

        let target = args[0].deref_container();
        let indices = self.resolve_multidim_indices(&target, &raw_indices)?;
        super::builtins_multidim_ops::refuse_text_index(&target, &indices)?;

        // A value deleted from a hash keeps its container.
        let selected = |value: Value| {
            if do_delete {
                pair_leaf_value(&target, value)
            } else {
                plain_leaf_value(&target, value)
            }
        };

        // Multi-result mode for Whatever/list indices
        if has_multi_indices(&indices) {
            // Collect leaves before potentially deleting
            let leaves = multidim_collect_leaves(self, &target, &indices)?;
            if do_delete {
                multidim_delete_leaves(&mut target.clone(), &indices, &leaves);
            }
            let mut out = Vec::new();
            for (path, value, is_hole) in leaves {
                // Canonical hole predicate (ADR-0049 §1.6/§4 slice 5) -- see
                // `multidim_exists_adverb_multi` in the sibling exists module.
                let exists = !value.is_nil() && !is_hole;
                let key = leaf_key_tuple(path);
                match adverb.as_str() {
                    "k" => {
                        if exists {
                            out.push(key);
                        }
                    }
                    "kv" => {
                        if exists {
                            out.push(key);
                            out.push(selected(value));
                        }
                    }
                    "p" => {
                        if exists {
                            out.push(Value::value_pair(key, pair_leaf_value(&target, value)));
                        }
                    }
                    "v" => {
                        if exists {
                            out.push(selected(value));
                        }
                    }
                    // Self-consistency with the plain (non-dyn) handlers above:
                    // a negated adverb keeps every leaf, filled or hole,
                    // reported as the raw value.
                    "not-k" | "not-kv" | "not-p" | "not-v" => {
                        out.push(negated_adverb_value_in_slice(&target, value));
                    }
                    _ => out.push(value),
                }
            }
            return Ok(Value::array(out));
        }

        // Determine existence from a pre-delete read: a non-existent element
        // reads as `Nil` or an `ArrayData::hole_at` hole (ADR-0049 §1.6/§4
        // slice 5), whereas `multidim_delete` returns the `Any` hole-value
        // for an out-of-range slot, which would wrongly look "present".
        let (read_value, read_is_hole) = multidim_index_with_hole(&target, &indices);
        let exists = !read_value.is_nil() && !read_is_hole;
        let value = if do_delete && exists {
            multidim_delete(&mut target.clone(), &indices)
        } else {
            read_value
        };

        let key = make_key_tuple(&indices);

        // Same shape/hole rules as `builtin_multidim_subscript_adverb` above
        // (see `multidim_missing_result`'s doc comment): a missing leaf
        // reports `()` for an in-bounds Array hole, `Nil` for everything
        // else that fails to resolve, `:kv` is always `()`, and every
        // negated adverb collapses to plain (raw) value access.
        match adverb.as_str() {
            "k" => Ok(if exists {
                key
            } else {
                multidim_missing_result()
            }),
            "kv" => {
                if exists {
                    let v = selected(value);
                    Ok(Value::array_with_kind(
                        crate::gc::Gc::new(crate::value::ArrayData::new(vec![key, v])),
                        ArrayKind::List,
                    ))
                } else {
                    Ok(multidim_empty_list())
                }
            }
            "p" => {
                if exists {
                    let v = pair_leaf_value(&target, value);
                    Ok(Value::value_pair(key, v))
                } else {
                    Ok(multidim_missing_result())
                }
            }
            "v" => {
                if exists {
                    Ok(selected(value))
                } else {
                    Ok(multidim_missing_result())
                }
            }
            "not-k" | "not-kv" | "not-p" | "not-v" => Ok(negated_adverb_value(&target, value)),
            _ => Ok(value),
        }
    }
}
