//! `$x[*-1]`, `$x[0, *-1]` and `$x[*]` for an `$x` that does not do
//! `Positional`.
//!
//! Rakudo reads such a value as a list of one item, itself (`Any.AT-POS`), but
//! calls the code of a subscript with the value's own `.elems`: `%h[*-1]` of a
//! one-key hash is the hash, of a two-key hash it is out of range. The plain
//! integer reads are arms of `exec_index_op_with_positional`; this file turns
//! a subscript that needs the element count into them.
use super::vm_range_subscript::{check_computed_positions, slice_position};
use super::vm_var_index_ops::{
    index_needs_target_elems, make_scalar_effective_index_failure, one_element_positional_read,
};
use super::*;
use crate::meta_ns::MetaNs;
use crate::opcode::compound_store_sites::CompoundStore;

/// What a positional store into a value that is one item addresses.
pub(crate) enum OneItemStore {
    /// `$x[0]`, `$x[*-1]`: the item.
    Item,
    /// `$x[0, 1]`, `$x[*]`: a slice of so many places. An empty slice stores
    /// nothing.
    Slice(usize),
    /// `%h[*]` of a hash of several pairs, none of which is a container.
    Pairs,
}

/// The value of a store into a slice of no places: the empty List.
// Cost: O(1).
pub(crate) fn empty_slice_value() -> Value {
    Value::array_with_kind(Value::array_arc(Vec::new()), ArrayKind::List)
}

impl Interpreter {
    /// What `target[index] = v` stores into, for a `target` that is one item.
    /// Any place but the first is out of range.
    // Cost: O(1) for an `Int`; else `.elems` and one call per code index, plus
    // O(k), k = indices.
    pub(crate) fn one_item_store_target(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<OneItemStore, RuntimeError> {
        let index = index.deref_container();
        let index = match index.descalarize().view() {
            ValueView::Sub(_) => index.descalarize(),
            _ => &index,
        };
        let out_of_range = |what: &str, at: i64| {
            Err(RuntimeError::out_of_range_named(
                what,
                Value::int(at),
                "0..0",
            ))
        };
        let (position, what) = match index.view() {
            // `*` names as many places as the value has elements, of which only
            // the first is there.
            ValueView::Whatever => {
                return Ok(match self.keyed_elems(target) {
                    Some(0) => OneItemStore::Slice(0),
                    None | Some(1) => OneItemStore::Slice(1),
                    Some(_) => OneItemStore::Pairs,
                });
            }
            ValueView::Sub(code) => {
                let elems = self.one_item_elems(target);
                (self.one_item_position(&code, elems)?, "Effective index")
            }
            _ => (index.clone(), "Index"),
        };
        if position.is_range() || position.as_list_items().is_some() {
            let places = crate::vm::vm_var_assign_index_named::finite_int_range_as_list(&position)
                .unwrap_or(position);
            return Ok(OneItemStore::Slice(
                crate::runtime::utils::value_to_list(&places).len(),
            ));
        }
        match slice_position(&position).unwrap_or_else(|| crate::runtime::to_int(&position)) {
            0 => Ok(OneItemStore::Item),
            at => out_of_range(what, at),
        }
    }

    /// Whether each of `dims` in `$x[i; j]` names the object `target` itself,
    /// which is one item. An index that names no place of it is out of range.
    // Cost: O(m), m = classes and roles of its type; else as
    // `one_item_store_target` for each index.
    pub(super) fn dims_name_the_one_item(
        &mut self,
        target: &Value,
        dims: &[Value],
    ) -> Result<bool, RuntimeError> {
        let held = target.deref_container().descalarize().clone();
        if !matches!(held.view(), ValueView::Instance { .. }) || !self.holds_one_item(&held) {
            return Ok(false);
        }
        for dim in dims {
            if !matches!(self.one_item_store_target(&held, dim)?, OneItemStore::Item) {
                return Ok(false);
            }
        }
        Ok(true)
    }

    /// `$object[*]`: what the object's iterator gives, which `.elems` does not
    /// count (`$parts[*]` lists three pairs). `None` for an object that is its
    /// own one element, for one made from `Array` or `List`, and where the
    /// program has a `postcircumfix:<[ ]>` of its own that may want the object.
    // Cost: O(n), n = the elements; O(1) besides the class lookups for `None`.
    pub(super) fn iterated_whatever_slice(
        &mut self,
        object: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if self.user_subscript_candidate_possible(
            crate::lexical_builtin_op::postcircumfix_of_subscript(true),
            true,
        ) {
            return Ok(None);
        }
        if object.is_match_instance() {
            return Ok(object
                .match_list()
                .map(|list| Value::array(crate::runtime::utils::value_to_list(&list))));
        }
        if let Some(storage) = self.storage_behind_subscript(object, false, "AT-KEY") {
            return Ok(Some(Value::array(crate::runtime::utils::value_to_list(
                &storage,
            ))));
        }
        if let Some(items) = self.try_user_iterator_items(object)? {
            return Ok(Some(Value::array(items)));
        }
        let is_supply = matches!(object.view(), ValueView::Instance { class_name, .. }
            if class_name == crate::sym!("Supply"));
        if !is_supply {
            return Ok(None);
        }
        let list = self.try_compiled_method_or_interpret(object.clone(), "list", Vec::new())?;
        let items = match list.view() {
            ValueView::LazyList(pulled) => self.force_lazy_list_bridge(&pulled)?,
            _ => crate::runtime::utils::value_to_list(&list),
        };
        Ok(Some(Value::array(items)))
    }

    /// Whether a variable holding `held` is itself the element the subscript
    /// after `ip` names when its position is 0 (`$x[0]` of an `Int`). A hash or
    /// an object is asked only for a positional subscript.
    // Cost: O(1); O(m) for an instance, m = classes and roles of its type.
    pub(super) fn variable_is_its_element(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        held: &Value,
    ) -> bool {
        if held.is_nil() || held.is_package_value() || held.is_proxy_value() {
            return false;
        }
        if held.is_one_element_scalar() && !matches!(held.view(), ValueView::Instance { .. }) {
            return true;
        }
        next_subscript_is_positional(code, ip) && self.holds_one_item(held)
    }

    /// `ASSIGN-POS` on an object, a hash or a quant hash that has no such
    /// method of its own: its one element is the container `place` names.
    /// `None` for any other call.
    // Cost: O(1) for another method; else as `holds_one_item`, plus O(k)
    // indices.
    pub(super) fn assign_to_one_item(
        &mut self,
        place: &crate::builtins::method_table::ReceiverPlace<'_>,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method != "ASSIGN-POS"
            || place
                .name()
                .is_some_and(|name| name.starts_with(['@', '%']))
        {
            return None;
        }
        let held = place.value().deref_container().descalarize().clone();
        let own = matches!(held.view(), ValueView::Instance { class_name, .. }
            if self.has_user_method_including_role(class_name.as_str(), "ASSIGN-POS"));
        if own || !self.holds_one_item(&held) {
            return None;
        }
        crate::builtins::method_table::assign_only_element(self, place, args)
    }

    /// The answer of a `:delete` that `deleted` ran: a value whose elements
    /// cannot be removed answers a Failure, in place of the operands above
    /// `below`. A slice of `count` keys of a Map answers a List of them; one of
    /// positions raises the error, as any other error is raised.
    // Cost: O(1); O(k) for a refused slice, k = positions.
    pub(super) fn answer_refused_removal(
        &mut self,
        deleted: Result<(), RuntimeError>,
        below: usize,
        count: Option<usize>,
    ) -> Result<(), RuntimeError> {
        match deleted {
            Err(refused)
                if refused.exception.is_none()
                    && (refused.message.starts_with("Can not remove values ")
                        || count.is_none()
                            && refused.message.starts_with("Can not remove elements ")) =>
            {
                self.stack.truncate(below);
                let failure = || RuntimeError::adhoc_failure(&refused.message);
                self.stack.push(match count {
                    Some(count) => Value::array((0..count).map(|_| failure()).collect()),
                    None => failure(),
                });
                Ok(())
            }
            other => other,
        }
    }

    /// Whether `value` is a container of a defined value that is one item.
    // Cost: as `variable_is_its_element`.
    pub(super) fn is_one_item_container(&mut self, value: Option<&Value>) -> bool {
        let Some(value) = value.filter(|value| value.is_container_ref()) else {
            return false;
        };
        let held = value.deref_container();
        !held.is_container_ref() && !held.is_proxy_value() && self.holds_one_item(&held)
    }

    // Cost: O(1); O(m) for an instance, m = classes and roles of its type.
    pub(crate) fn holds_one_item(&mut self, held: &Value) -> bool {
        crate::runtime::types::value_is_defined(held)
            && (held.is_one_element_under_positional_subscript() || self.instance_is_one_item(held))
    }

    /// `$x[0]` in container mode, the target and the index on the stack top: a
    /// target that is the container of one item is itself the element, and a
    /// slice of nothing but position 0 is a List of it. Any other subscript of
    /// such a target is left to read the value.
    // Cost: `one_item_store_target`'s; O(k) for a slice, k = positions.
    pub(super) fn take_one_item_container(
        &mut self,
        is_positional: bool,
        slices: bool,
    ) -> Result<bool, RuntimeError> {
        let Some(at) = self.stack.len().checked_sub(2) else {
            return Ok(false);
        };
        if !self.stack[at].is_container_ref() {
            return Ok(false);
        }
        let (target, index) = (self.stack[at].clone(), self.stack[at + 1].clone());
        if !self.is_one_item_container(Some(&target)) {
            return Ok(false);
        }
        let held = target.deref_container();
        let element = match is_positional
            .then(|| self.one_item_store_target(&held, &index))
            .transpose()
        {
            Ok(Some(OneItemStore::Item)) => Some(target),
            Ok(Some(OneItemStore::Slice(count))) if slices && names_first_only(&index) => Some(
                Value::array_with_kind(Value::array_arc(vec![target; count]), ArrayKind::List),
            ),
            // The read of the value answers, or fails, as a plain subscript.
            _ => None,
        };
        match element {
            Some(element) => {
                self.stack.truncate(at);
                self.stack.push(element);
                Ok(true)
            }
            None => {
                self.stack[at] = held;
                Ok(false)
            }
        }
    }

    /// The `.elems` a subscript of `target`, which is one item, goes by.
    // Cost: O(1) for a core value; a call for an object with its own `elems`.
    fn one_item_elems(&mut self, target: &Value) -> i64 {
        match target.view() {
            ValueView::Hash(items) => items.len() as i64,
            _ => self.subscripted_elems(target),
        }
    }

    /// The refusal of `target[...]:delete` for a defined `target` that is one
    /// item, a string of codepoints or a buffer.
    // Cost: O(1) for a core value; O(m) for an instance, m = classes and
    // roles of its type.
    pub(crate) fn refuse_positional_delete(
        &mut self,
        target: &Value,
        index: Option<&Value>,
    ) -> Result<(), RuntimeError> {
        let held = target.deref_container();
        let held = held.descalarize();
        // `%h[*]:delete` of an empty hash names no element.
        if index.is_some_and(|index| matches!(index.view(), ValueView::Whatever))
            && self.keyed_elems(held) == Some(0)
        {
            return Ok(());
        }
        if index.is_some_and(super::vm_var_delete_ops::names_nothing) {
            return Ok(());
        }
        let refused = match held.view() {
            ValueView::Uni(_) => true,
            ValueView::Instance { class_name, .. } => {
                (self.instance_is_one_item(held) || Self::is_buf_value(held))
                    && !self.has_user_method_including_role(class_name.as_str(), "DELETE-POS")
            }
            _ => held.is_one_element_under_positional_subscript(),
        };
        if refused && crate::runtime::types::value_is_defined(held) {
            return Err(RuntimeError::new(format!(
                "Can not remove elements from a {}",
                crate::value::what_type_name(held)
            )));
        }
        Ok(())
    }

    /// The refusal of `target{...}:delete` / `target[...]:delete` for an object
    /// of a user class that has no `DELETE-KEY` / `DELETE-POS`. The caller has
    /// checked that the class declares none.
    // Cost: O(m), m = classes in the MRO.
    pub(super) fn refuse_object_delete(
        &mut self,
        target: &Value,
        kind: crate::opcode::SubscriptKind,
    ) -> Result<(), RuntimeError> {
        let what = match kind {
            crate::opcode::SubscriptKind::Positional => "elements",
            crate::opcode::SubscriptKind::Associative => "values",
            crate::opcode::SubscriptKind::Unknown => return Ok(()),
        };
        let held = target.deref_container();
        let held = held.descalarize();
        let ValueView::Instance { class_name, .. } = held.view() else {
            return Ok(());
        };
        if !self
            .types
            .instance_is_plain_user_object(class_name.as_str())
            || crate::vm::vm_storage_backed_instance::backing_container(held).is_some()
        {
            return Ok(());
        }
        Err(RuntimeError::new(format!(
            "Can not remove {what} from a {}",
            crate::value::user_facing_type_name(class_name.as_str())
        )))
    }

    /// `$x[0]++`, `$x[*-1]--` where the variable holds the defined value
    /// `held` that is one item: the values before and after the step. The hash
    /// of a `%h` is no container, so it is refused. `None` for a variable
    /// holding anything else, and for a slice.
    // Cost: `one_item_store_target`'s, plus the step and the assignment.
    pub(super) fn step_one_item(
        &mut self,
        code: &CompiledCode,
        (name_idx, slot): (u32, Option<u32>),
        held: &Value,
        index: &Value,
        step: CompoundStore,
    ) -> Result<Option<(Value, Value)>, RuntimeError> {
        if !crate::runtime::types::value_is_defined(held)
            || !(held.is_one_element_under_positional_subscript()
                || self.instance_is_one_item(held))
        {
            return Ok(None);
        }
        if let OneItemStore::Slice(_) | OneItemStore::Pairs =
            self.one_item_store_target(held, index)?
        {
            return Ok(None);
        }
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        if name.starts_with('%')
            || self
                .check_readonly_for_modify_sym(name, code.const_sym(name_idx))
                .is_err()
        {
            let op = step.step_routine().unwrap_or_default();
            return Err(
                crate::runtime::incdec_rw_sub::incdec_requires_mutable_error(op, Some(held)),
            );
        }
        self.step_index_zero(code, name_idx, slot, held, step)
            .map(Some)
    }

    /// The value of `target[index]` when `target` is one item and `index`
    /// needs its element count; `None` sends the read down the general path.
    // Cost: O(1) when the index holds no code and is no `*`; else `.elems`,
    // plus O(k) and one call per code index, k = indices.
    pub(super) fn one_item_computed_subscript(
        &mut self,
        target: &Value,
        index: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        // `IO::Path::Parts` is a `Positional` that counts as one element.
        if matches!(target.view(), ValueView::Instance { class_name, .. }
                if class_name == crate::sym!("IO::Path::Parts"))
            && let ValueView::Sub(code) = index.view()
        {
            let elems = self.subscripted_elems(target);
            let position = self.one_item_position(&code, elems)?;
            if matches!(position.view(), ValueView::Int(at) if !(0..3).contains(&at)) {
                return Ok(Some(Value::NIL));
            }
            return self
                .try_compiled_method_or_interpret(target.clone(), "AT-POS", vec![position])
                .map(Some);
        }
        if matches!(index.view(), ValueView::Whatever) {
            // `%h[*]` lists the pairs, which is the general path's answer.
            return Ok(self
                .instance_is_one_item(target)
                .then(|| Value::array(vec![target.clone()])));
        }
        if !index_needs_target_elems(index)
            || matches!(index.view(), ValueView::Array(_, ArrayKind::ItemList))
            || !(target.is_one_element_under_positional_subscript()
                || self.instance_is_one_item(target))
        {
            return Ok(None);
        }
        let elems = self.one_item_elems(target);
        if let ValueView::Array(indices, _) = index.view() {
            let indices: Vec<Value> = indices.iter().cloned().collect();
            let mut positions = Vec::with_capacity(indices.len());
            for item in indices {
                positions.push(match item.view() {
                    ValueView::Sub(code) => self.one_item_position(&code, elems)?,
                    _ => item,
                });
            }
            return Ok(Some(one_element_positional_read(
                target,
                &Value::array(positions),
            )));
        }
        let ValueView::Sub(code) = index.view() else {
            return Ok(None);
        };
        let position = self.one_item_position(&code, elems)?;
        Ok(Some(match position.view() {
            ValueView::Int(i) if i != 0 => make_scalar_effective_index_failure(i),
            _ => one_element_positional_read(target, &position),
        }))
    }

    /// Whether the variable `name_idx` is a `%h`, or a name bound to one
    /// (`my $p := %h`, the parameter `\p` of `f(%h)`): no Scalar holds its Hash.
    // Cost: O(1).
    pub(super) fn names_a_hash_variable(&self, code: &CompiledCode, name_idx: u32) -> bool {
        if crate::vm::vm_value_helpers::const_str(code, name_idx).starts_with('%') {
            return true;
        }
        self.env()
            .get_sym(MetaNs::SigillessAlias.key(code.const_sym(name_idx)))
            .is_some_and(
                |target| matches!(target.view(), ValueView::Str(name) if name.starts_with('%')),
            )
    }

    /// How many elements a hash or a QuantHash has; `None` for another value.
    // Cost: O(1) for a hash; `.elems` for a QuantHash.
    pub(crate) fn keyed_elems(&mut self, value: &Value) -> Option<i64> {
        match value.view() {
            ValueView::Hash(items) => Some(items.len() as i64),
            ValueView::Set(..) | ValueView::Bag(..) | ValueView::Mix(..) => {
                Some(self.subscripted_elems(value))
            }
            _ => None,
        }
    }

    /// What the code of a subscript answers for `elems` elements: an `Int`
    /// position, or a list of them.
    // Cost: one call, plus O(p), p = positions of a range or a list.
    fn one_item_position(
        &mut self,
        code: &crate::gc::Gc<crate::value::SubData>,
        elems: i64,
    ) -> Result<Value, RuntimeError> {
        let position = self.call_subscript_code_checked(code, elems)?;
        crate::vm::vm_var_ops::throw_if_failure(&position)?;
        if position.is_range() || position.as_list_items().is_some() {
            check_computed_positions(&position)?;
            return Ok(
                crate::vm::vm_var_assign_index_named::finite_int_range_as_list(&position)
                    .unwrap_or(position),
            );
        }
        Ok(slice_position(&position).map_or(position, Value::int))
    }

    /// Whether `target` is an object whose `[...]` is `Any`'s: no positional
    /// storage, no `AT-POS` of its own, and no `Positional` role.
    // Cost: O(m), m = classes and roles of the instance's type.
    pub(crate) fn instance_is_one_item(&mut self, target: &Value) -> bool {
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return false;
        };
        let class = class_name.as_str();
        !(attributes.contains_key(crate::symbol::wk::array_storage())
            || attributes.contains_key("list")
            || target.is_match_instance()
            || crate::runtime::utils::is_native_elems_class(class)
            || self.class_has_native_at_pos(class_name)
            || self.has_user_method_including_role(class, "AT-POS")
            || self.type_matches_value("Positional", target)
            || (!self.types.has_class(class) && self.type_matches_value("Iterable", target))
            || self.is_iterator_sequence_instance(target))
    }
    /// Whether `class` or a class it inherits from, other than `Any`, has an
    /// `AT-POS` row of its own (`Backtrace`, `Uni`, `IO::Path::Parts`, ...).
    // Cost: O(c), c = classes in the MRO.
    fn class_has_native_at_pos(&self, class: Symbol) -> bool {
        self.types
            .mro_syms_readonly(class.as_str())
            .iter()
            .chain(std::iter::once(&class))
            .take_while(|owner| **owner != crate::symbol::wk::any())
            .any(|owner| {
                crate::builtins::method_table::owner_row(*owner, crate::sym!("AT-POS"), 1).is_some()
            })
    }
}

/// Whether the subscript whose target is read at `ip` is written `[...]`.
// Cost: O(1), a bounded scan.
fn next_subscript_is_positional(code: &CompiledCode, ip: usize) -> bool {
    code.ops
        .iter()
        .skip(ip + 1)
        .take(8)
        .find_map(|op| match op {
            OpCode::IndexAutovivifyLazy { is_positional }
            | OpCode::IndexAutovivifyLazyTerminal { is_positional, .. }
            | OpCode::IndexTailElem { is_positional } => Some(*is_positional),
            OpCode::IndexArgRef(mark) => Some(mark.is_positional),
            OpCode::TagElementSource { positional, .. } => Some(*positional),
            _ => None,
        })
        .unwrap_or(false)
}

/// Whether the slice `index` names no position but 0.
// Cost: O(k), k = positions.
fn names_first_only(index: &Value) -> bool {
    match index.view() {
        ValueView::Array(positions, _) => positions
            .iter()
            .all(|at| matches!(at.deref_container().view(), ValueView::Int(0))),
        _ => false,
    }
}

/// How many positions the subscript `index` of a slice names, or `None` for a
/// single one.
// Cost: O(1).
pub(super) fn slice_length(index: &Value) -> Option<usize> {
    match index.view() {
        ValueView::Array(items, kind) if !kind.is_itemized() => Some(items.len()),
        ValueView::Range(from, to) => {
            Some(usize::try_from(to.saturating_sub(from).saturating_add(1)).ok()?)
        }
        ValueView::RangeExcl(from, to) => Some(usize::try_from(to.saturating_sub(from)).ok()?),
        _ => None,
    }
}
