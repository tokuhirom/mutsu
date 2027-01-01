//! Shared support for the multidim (`;`-separated) subscript builtins, plus
//! the `:delete` handler.
//!
//! The adverb handlers themselves live in the two sibling modules
//! `builtins_multidim_subscript_adverb` (`:v`/`:k`/`:p`/`:kv` and their
//! dynamic-`:$delete` twins) and `builtins_multidim_exists_adverb`
//! (`:exists` and its secondary adverbs). Everything three of them share --
//! index resolution, the miss-shape rules, the local-slot writeback -- is
//! here.

use super::*;
use crate::value::ArrayKind;

use super::builtins_multidim::{
    array_to_list, has_multi_indices, is_positional_target, is_resolved_per_level,
    multidim_collect_leaves, multidim_delete, multidim_delete_leaves, multidim_index, multidim_index_with_hole,
};

/// The empty-list `()` a missing multidim leaf reports for a plain
/// (non-negated) value adverb (`:v`/`:k`/`:p`/`:kv`) -- matching raku, which
/// answers `()` rather than `Nil` for a hole under these adverbs.
pub(super) fn multidim_empty_list() -> Value {
    Value::array_with_kind(
        crate::gc::Gc::new(crate::value::ArrayData::new(vec![])),
        ArrayKind::List,
    )
}

/// `@a[1;**]` of an array without a shape: each dimension is read as an `Int`,
/// which a `HyperWhatever` has not.
// Cost: O(d), d = the dimensions.
pub(crate) fn refuse_open_dimension(target: &Value, dims: &[Value]) -> Result<(), RuntimeError> {
    let is_open = |dim: &Value| matches!(dim.view(), ValueView::HyperWhatever);
    let refused = dims.len() > 1
        && dims.iter().any(is_open)
        && target.with_deref(|v| {
            let items = v.descalarize();
            matches!(items.view(), ValueView::Array(..))
                && !crate::runtime::utils::is_shaped_array(items)
        });
    if !refused {
        return Ok(());
    }
    Err(RuntimeError::typed_msg(
        "X::Multi::NoMatch",
        "Cannot resolve caller Int(HyperWhatever:D: ); none of these signatures matches:\n    (Mu:U \\v:: *%_)",
    ))
}

/// The refusal of a `:delete` from `item`, which is a list of one.
// Cost: O(1).
fn one_item_removal_error(item: &Value) -> RuntimeError {
    RuntimeError::new(format!(
        "Can not remove elements from a {}",
        crate::value::types::what_type_name(item)
    ))
}

/// The arguments of a multidim adverb builtin from its dimensions on: those,
/// then the condition of `:k($ok)` and the mark of a `[ ]` subscript.
pub(super) struct MultidimExtras<'a> {
    pub(super) dims: &'a [Value],
    condition: Option<bool>,
    positional: bool,
}

impl<'a> MultidimExtras<'a> {
    // Cost: O(1).
    pub(super) fn of(args: &'a [Value]) -> Self {
        let (positional, args) = match args {
            [rest @ .., mark] if mark.as_str() == Some(crate::ast::SUBSCRIPT_POSITIONAL_MARKER) => {
                (true, rest)
            }
            _ => (false, args),
        };
        let (condition, dims) = match args {
            [rest @ .., mark, condition] if mark.as_str() == Some("__adverb_cond__") => {
                (Some(condition.truthy()), rest)
            }
            _ => (None, args),
        };
        Self {
            dims,
            condition,
            positional,
        }
    }

    /// The mode of `adverb`: `:k($ok)` is `:!k` for a false `$ok`.
    // Cost: O(1).
    pub(super) fn conditional(&self, adverb: String) -> String {
        match self.condition {
            Some(false) => format!("not-{adverb}"),
            _ => adverb,
        }
    }
}

impl Interpreter {
    /// The list of one that `target[i;j]` reads, when `target` is no
    /// `Positional`.
    // Cost: O(1); O(m) for an instance, m = classes and roles of its type.
    pub(super) fn one_item_level(
        &mut self,
        target: &Value,
        extras: &MultidimExtras<'_>,
    ) -> Option<Value> {
        let held = target.deref_container();
        (extras.positional && self.holds_one_item(held.descalarize())).then(|| {
            Value::array_with_kind(
                Value::array_arc(vec![held.descalarize().clone()]),
                crate::value::ArrayKind::List,
            )
        })
    }
}

/// `@a["k";0]:v` of an array: a dimension is read as an `Int`, which a string
/// that is no number has not. An empty array has no row to read the dimensions
/// below the first one.
// Cost: O(n), n = the indices of all dimensions and their characters.
pub(super) fn refuse_text_index(target: &Value, dims: &[Value]) -> Result<(), RuntimeError> {
    if !is_positional_target(target) {
        return Ok(());
    }
    let read = match target.descalarize().view() {
        ValueView::Array(items, _) if items.is_empty() => dims.len().min(1),
        // Nothing is read below a dimension that selects nothing.
        _ => dims.iter().position(selects_nothing).unwrap_or(dims.len()),
    };
    refuse_text_dimension(&dims[..read])
}

/// Whether the dimension `dim` is a list without elements.
// Cost: O(1).
fn selects_nothing(dim: &Value) -> bool {
    dim.as_list_items().is_some_and(|items| items.is_empty())
}

// Cost: as `refuse_text_index`.
fn refuse_text_dimension(dims: &[Value]) -> Result<(), RuntimeError> {
    for dim in dims {
        match dim.view() {
            ValueView::Str(s)
                if crate::runtime::str_numeric::parse_raku_str_to_numeric(&s).is_none() =>
            {
                return Err(crate::builtins::methods_0arg::str_numeric_error(&s));
            }
            ValueView::Array(items, kind) if !kind.is_itemized() => {
                for item in items.iter() {
                    refuse_text_dimension(std::slice::from_ref(&item.deref_container()))?;
                }
            }
            _ => {}
        }
    }
    Ok(())
}

/// What a plain (non-negated) `:v`/`:k`/`:p` adverb reports for a missing
/// leaf. Two things decide it: WHICH kind of "missing" it is, and the
/// language version in effect.
///
/// It is decided by the language version alone -- the KIND of miss (an
/// in-bounds Array hole, an out-of-range coordinate, a missing Hash key) does
/// not matter, verified against `raku` for all three:
///
/// - **6.e** answers `Nil`. `roast/S32-hash/multislice-6e.t` and
///   `roast/S32-array/multislice-6e.t` (both `use v6.e.PREVIEW`, both
///   whitelisted) assert exactly that, for a missing Hash key and for an
///   out-of-range index into a plain nested/autoviv array respectively.
/// - **6.d and earlier** answer the empty list `()`:
///   `raku -e 'my @a[2;2]; @a[0;0]=1; say (@a[5;5]:v).raku'` prints `()`, and
///   so does the in-bounds-hole spelling `my @c; @c[0;1]=5; (@c[0;0]:v)`.
///   (6.d has no `postcircumfix:<{; }>` `:v`/`:k`/`:p` candidate at all, so
///   the Hash spelling is unconstrained there and follows the same rule.)
///
/// mutsu used to answer `Nil` under both versions for anything that resolved
/// to a bare `Value::NIL`, and `()` for a hole marker -- one rule could not
/// satisfy both versions, and roast (authoritative, CI-gating) won. See
/// `news/2026-09/associative-multidim-subscript.md` for the version branch
/// that made the split cheap.
///
/// `:kv` does not use this -- it is always `()` for every kind of miss, under
/// every version.
pub(super) fn multidim_missing_result() -> Value {
    if crate::parser::current_language_version().starts_with("6.e") {
        Value::NIL
    } else {
        multidim_empty_list()
    }
}

/// Whether the language is 6.e or later and `dims` name one element by as many
/// numbers as the shaped array `target` has dimensions.
// Cost: O(d), d = dimensions.
fn one_element_from_6e(target: &Value, dims: &[Value]) -> bool {
    crate::parser::current_language_version().starts_with("6.e")
        && crate::runtime::utils::shaped_array_shape(target)
            .is_some_and(|shape| shape.len() == dims.len())
        && dims.iter().all(|dim| matches!(dim.view(), ValueView::Int(i) if i >= 0))
}

/// The `Int` a string, a `Num` or a `Rat` index stands for; any other index
/// as it is.
// Cost: O(1), or the length of a string.
fn position_key(index: Value) -> Value {
    match index.view() {
        ValueView::Num(f) if f >= 0.0 => Value::int(f as i64),
        ValueView::Rat(n, d) if d != 0 => Value::int(n / d),
        ValueView::Str(s) => s.parse::<i64>().map_or_else(|_| index.clone(), Value::int),
        _ => index,
    }
}

impl Interpreter {
    /// `:delete` on an ASSOCIATIVE multi-dim subscript (`%h{1;2}:delete`).
    ///
    /// `postcircumfix:<{; }>` has exactly two candidates -- `(\SELF, @indices)`
    /// and `(\SELF, @indices, :$exists!)` -- so this does not resolve at all.
    /// mutsu used to accept it and delete the innermost key, which is the worst
    /// of both: neither rakudo's refusal nor a behaviour anyone can rely on.
    /// The positional spelling (`@a[1;2]:delete`, `postcircumfix:<[; ]>`) IS
    /// valid and keeps [`Self::builtin_multidim_delete`]; the parser picks
    /// between the two by subscript form (`multidim_delete_fn`).
    pub(super) fn builtin_multidim_delete_assoc(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        // A shaped hash (`my %h{Str;Int}`, #19283) deletes the entry the key
        // list names, as rakudo 2026.11's `Hash::Shaped.DELETE-KEY` does.
        if let Some((target, dims)) = args.split_first()
            && let Some(list) = self.shaped_hash_subscript_op(
                &target.deref_container(),
                dims,
                crate::runtime::methods_shaped_hash::PrefixOp::Delete,
            )?
        {
            return Ok(list);
        }
        if let Some((target, dims)) = args.split_first()
            && let Some((_, removed)) =
                self.shaped_hash_exists_or_delete(&mut target.deref_container(), dims, true)?
        {
            return Ok(removed);
        }
        let msg = concat!(
            "Cannot resolve caller postcircumfix:<{; }>(Hash:D, List:D, :delete); ",
            "none of these signatures matches:\n",
            "    (\\SELF, @indices)\n",
            "    (\\SELF, @indices, :$exists!)"
        )
        .to_string();
        let mut attrs = std::collections::HashMap::new();
        attrs.insert("message".to_string(), Value::str(msg.clone()));
        attrs.insert(
            "name".to_string(),
            Value::str("postcircumfix:<{; }>".to_string()),
        );
        let ex = Value::make_instance(crate::sym!("X::Multi::NoMatch"), attrs);
        let mut err = RuntimeError::new(msg);
        err.exception = Some(Box::new(ex));
        Err(err)
    }

    /// Handle :delete on multidim index.
    /// Args: [target, dim0, dim1, ...]
    // Cost: O(l), l = leaves the dimensions name.
    pub(super) fn builtin_multidim_delete(
        &mut self,
        args: &[Value],
    ) -> Result<Value, RuntimeError> {
        if args.len() < 2 {
            return Err(RuntimeError::new(
                "__mutsu_multidim_delete expects a target and indices",
            ));
        }
        let mut raw_indices = args[1..].to_vec();
        // `@a[|| @list]:delete` passes the `||` operand list as a single
        // dimension; expand its elements into the real dimensions (the delete
        // counterpart of `expand_pipe_multidim_dims`). A single-dimension
        // multidim subscript is only ever produced by `||`.
        if raw_indices.len() == 1
            && let Some(items) = raw_indices[0].as_list_items()
        {
            raw_indices = items.to_vec();
        }
        // The container itself: deleting writes through its node, which the
        // variable, attribute or element that holds it shares.
        let mut target_val = args[0].deref_container();
        if let Some(refusal) =
            crate::vm::vm_shaped_bounds::slot_refusal(&target_val, false, raw_indices.len())
        {
            return Err(refusal);
        }
        // `%h[0;0]:delete`: nothing can be taken out of a list of one. Before
        // 6.e a `{ }` subscript with several dimensions has its own builtin;
        // from then on the two look alike, so a hash is left to its keys.
        let held = target_val.descalarize().clone();
        let may_be_keyed = raw_indices.len() < 2
            || crate::parser::current_language_version().starts_with("6.e");
        if !may_be_keyed && self.declares_element_accessor(&held, "DELETE-POS") {
            return self.try_compiled_method_or_interpret(held, "DELETE-POS", raw_indices);
        }
        if (!may_be_keyed || held.is_one_element_scalar()) && self.holds_one_item(&held) {
            if raw_indices.first().is_some_and(selects_nothing) {
                return Ok(multidim_empty_list());
            }
            return Err(one_item_removal_error(&held));
        }
        let indices = self.resolve_multidim_indices(&target_val, &raw_indices)?;
        refuse_text_index(&target_val, &indices)?;
        if let [level @ .., _] = indices.as_slice()
            && !level.is_empty()
            && is_positional_target(&target_val)
            && !has_multi_indices(&indices)
        {
            let (row, is_hole) = multidim_index_with_hole(&target_val, level);
            let row = row.deref_container();
            if !is_hole && self.holds_one_item(row.descalarize()) {
                return Err(one_item_removal_error(row.descalarize()));
            }
        }
        if is_positional_target(&target_val)
            && let Some(index) = reached_negative_index(&target_val, &indices)
        {
            return Err(crate::vm::vm_var_assign_typed::make_out_of_range_error(index));
        }
        // A shaped array (`my @a[2;2]`) has fixed dimensions; an out-of-range
        // index in any dimension is an error (raku throws X::AdHoc), not a
        // silent no-op that yields Any.
        // From 6.e on such an element is `Nil`, as one that was never set.
        match self.shaped_subscript(&target_val, &raw_indices) {
            Err(_) if one_element_from_6e(&target_val, &raw_indices) => return Ok(Value::NIL),
            checked => checked?,
        };
        // Multi-result mode for Whatever/list indices: collect each leaf, then
        // delete, returning the deleted values (each decontainerized).
        if has_multi_indices(&indices) {
            let leaves = multidim_collect_leaves(self, &target_val, &indices)?;
            multidim_delete_leaves(&mut target_val, &indices, &leaves);
            let values: Vec<Value> = leaves
                .into_iter()
                .map(|(_, v, _)| array_to_list(v))
                .collect();
            return Ok(Value::array(values));
        }
        // A non-existent (out-of-range) element deletes to `Nil`, not the `Any`
        // hole-value that `multidim_delete` returns for a missing slot.
        if multidim_index(&target_val, &indices).is_nil() {
            return Ok(Value::NIL);
        }
        let result = multidim_delete(&mut target_val, &indices);
        // Decontainerize the deleted element (Array leaf → List), matching
        // raku's multi-dim `:delete` return value.
        Ok(array_to_list(result))
    }

    /// After a subscript's `:delete` with a value adverb mutates the env copy of `@a`/`%h` in place,
    /// mirror the mutated container back into the caller frame's local slot.
    /// `my @a` lives in a local slot (dual store), so mutating only env would
    /// leave the slot stale and `say @a` would read the pre-delete value.
    /// (The single-dim `DeleteIndexNamed` opcode does the same writeback.)
    pub(super) fn writeback_multidim_var_to_local(&mut self, var_name: &str) {
        let caller_code = self.current_code;
        if caller_code == 0 {
            return;
        }
        if let Some(updated) = self.env.get(var_name).cloned() {
            // SAFETY: `current_code` is the address of the live bytecode frame
            // that invoked this builtin (an ancestor on the call stack, valid
            // for the synchronous duration of this call).
            let code = unsafe { &*(caller_code as *const crate::opcode::CompiledCode) };
            // `slot` is a position in the *caller code's* local-name table, but
            // `self.locals` is the currently-executing frame's locals vec. When
            // this builtin runs nested below a different frame, that frame can
            // have fewer locals than the caller code names (the two are not the
            // same length), so the slot index may be out of range — guard it to
            // avoid an index-out-of-bounds panic (regression from #3748 surfaced
            // by S32-array/multislice-6e.t). A missing slot means the local does
            // not exist in this frame, so the env value already holds the result
            // and skipping the mirror is correct.
            if let Some(slot) = code.locals.iter().position(|n| n == var_name)
                && slot < self.locals.len()
            {
                self.locals[slot] = updated;
            }
        }
    }

    /// Resolve WhateverCode indices: if an index is a Sub (WhateverCode),
    /// call it with the current dimension's array length.
    pub(super) fn resolve_multidim_indices(
        &mut self,
        target: &Value,
        indices: &[Value],
    ) -> Result<Vec<Value>, RuntimeError> {
        // `%h{||@path}`: one written dimension holds the list of dimensions.
        let path = match indices {
            [only] => only.as_list_items().map(|items| items.to_vec()),
            _ => None,
        };
        let indices = path.as_deref().unwrap_or(indices);
        let indices = &self.read_existing_dimensions(target, indices.to_vec())?;
        self.read_rows_of_dims(target, indices)?;
        // A Range (or Seq) in a subscript dimension is a multi-key slice
        // (`%h{1;1..3}`), so expand it to its element list up front — then the
        // existing multi-index path (`has_multi_indices` / collect-leaves) walks
        // each key, exactly as it already does for a comma list (`%h{1;2,3}`).
        // An unbounded-end range (`1^..*`) is deferred to the per-level walk
        // below, which knows the axis length to clamp against.
        let indices: Vec<Value> = indices
            .iter()
            .map(|idx| {
                if (idx.is_range() || matches!(idx.view(), ValueView::Seq(_)))
                    && !crate::runtime::utils::subscript_range_end_unbounded(idx)
                {
                    Value::array(crate::runtime::utils::value_to_list(idx))
                } else {
                    idx.clone()
                }
            })
            .collect();
        refuse_open_dimension(target, &indices)?;
        // A dimension that counts from the end of its level is a slice, which
        // the walk of the leaves resolves at each level. From 6.e a code object
        // is a slice only next to another one.
        let from_6e = crate::parser::current_language_version().starts_with("6.e");
        let is_slice = |dim: &Value| {
            !matches!(dim.view(), ValueView::Sub(..)) && has_multi_indices(std::slice::from_ref(dim))
        };
        if indices.len() > 1
            && indices.iter().any(is_resolved_per_level)
            && (!from_6e || indices.iter().any(is_slice))
            && is_positional_target(target)
        {
            return indices
                .into_iter()
                .map(|dim| match dim.view() {
                    ValueView::Whatever | ValueView::Array(..) => Ok(dim),
                    _ if is_resolved_per_level(&dim) => Ok(dim),
                    _ => self.object_subscript(dim).map(position_key),
                })
                .collect();
        }
        let mut resolved = Vec::with_capacity(indices.len());
        // Read through a `ContainerRef`/`Scalar` so the WhateverCode length probe
        // (`match current { Array => len }`) sees the real container.
        let mut current = target.with_deref(|v| v.descalarize().clone());
        for idx in &indices {
            match idx.view() {
                ValueView::Sub(..) => {
                    // WhateverCode: call with array length
                    let len = match current.view() {
                        ValueView::Array(items, ..) => Value::int(items.len() as i64),
                        _ => Value::int(0),
                    };
                    let result = self.call_sub_value(idx.clone(), vec![len])?;
                    // Navigate to next dimension
                    let resolved_idx = result.clone();
                    current = multidim_index(&current, std::slice::from_ref(&resolved_idx));
                    resolved.push(result);
                }
                ValueView::Array(items, ..)
                    if items.iter().any(crate::runtime::utils::holds_code) =>
                {
                    // `@a[0, *-1; 0]:exists`: elements that count from the end
                    // of this level. Later dimensions are measured on the
                    // first selected row.
                    let len = match current.view() {
                        ValueView::Array(items, ..) => Value::int(items.len() as i64),
                        _ => Value::int(0),
                    };
                    let mut list = Vec::with_capacity(items.len());
                    for item in items.iter() {
                        list.push(if crate::runtime::utils::holds_code(item) {
                            self.call_sub_value(item.deref_clone(), vec![len.clone()])?
                        } else {
                            item.clone()
                        });
                    }
                    current = multidim_index(&current, &list[..1]);
                    resolved.push(Value::array(list));
                }
                _ if crate::runtime::utils::subscript_range_end_unbounded(idx) => {
                    // Unbounded-end range dimension (`1^..*`): clamp to this
                    // level's length now that it is known.
                    let len = match current.view() {
                        ValueView::Array(items, ..) => items.len(),
                        _ => 0,
                    };
                    let expanded = Value::array(
                        crate::runtime::utils::expand_unbounded_range_dim(idx, len)
                            .unwrap_or_default(),
                    );
                    current = multidim_index(&current, std::slice::from_ref(&expanded));
                    resolved.push(expanded);
                }
                _ => {
                    // Coerce a non-Int scalar array index (`"0"`, `0e0`, `0/1`)
                    // to its Int so the key tuple (`:k`/`:p`) and the element
                    // lookup use `(0,0,0)`, not the raw `("0",0e0,0.0)`. Only do
                    // this when the current level is an array — a Str into a hash
                    // is a genuine key and must stay a string.
                    let idx = &if matches!(current.view(), ValueView::Array(..)) {
                        self.object_subscript(idx.clone())?
                    } else {
                        idx.clone()
                    };
                    let coerced = if matches!(current.view(), ValueView::Array(..)) {
                        position_key(idx.clone())
                    } else {
                        idx.clone()
                    };
                    current = multidim_index(&current, std::slice::from_ref(&coerced));
                    resolved.push(coerced);
                }
            }
        }
        Ok(resolved)
    }
}

/// The first negative index that `indices` reach in `target`: one behind a row
/// that is not there, or behind a dimension without indices, names nothing.
// Cost: O(l), l = rows the dimensions name.
fn reached_negative_index(target: &Value, indices: &[Value]) -> Option<i64> {
    let (dim, rest) = indices.split_first()?;
    if let Some(index) = dim.as_int() {
        if index < 0 {
            return Some(index);
        }
        if rest.is_empty() {
            return None;
        }
        let row = target.deref_container();
        let row = row.as_list_items()?.get(index as usize)?.clone();
        return reached_negative_index(&row, rest);
    }
    if let Some(dims) = dim.as_list_items() {
        return dims.iter().find_map(|index| {
            let mut path = vec![index.clone()];
            path.extend_from_slice(rest);
            reached_negative_index(target, &path)
        });
    }
    // `*`: every row.
    if rest.is_empty() {
        return None;
    }
    let target = target.deref_container();
    let rows = target.as_list_items()?;
    rows.iter().find_map(|row| reached_negative_index(row, rest))
}
