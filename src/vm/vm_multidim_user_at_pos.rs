//! Multi-dim subscripts on a user object with its own `AT-POS` or `AT-KEY`
//! (#21477).
//!
//! `r[1;2]` on an object whose class (or the role it puns) declares
//! `method AT-POS($p, $q?)` is `r.AT-POS(1, 2)` in rakudo. A subscript with a
//! slice dimension (`r[*;1]`), and any subscript by keys, descends one
//! dimension at a time: `r.AT-POS(0)`, and the next dimension in its answer.
//! The container walker cannot see a user object's storage, so such an object
//! is read here.

use super::vm_var_multidim_ops::{
    assoc_multislice, dim_is_read_slice, normalize_multidim_dim, not_associative,
    reads_through_at_pos,
};
use super::*;

impl Interpreter {
    /// Whether `target` is an instance whose class declares (or composes) its
    /// own `AT-POS`.
    // Cost: O(m), m = the class's MRO (one user-method lookup).
    pub(super) fn instance_has_user_at_pos(&mut self, target: &Value) -> bool {
        self.instance_has_own_method(target, "AT-POS")
    }

    // Cost: as `instance_has_user_at_pos`.
    fn instance_has_own_method(&mut self, target: &Value, method: &str) -> bool {
        match target.view() {
            ValueView::Instance { class_name, .. } => {
                self.has_user_method(class_name.as_str(), method)
            }
            _ => false,
        }
    }

    /// Whether a multi-dim read of `target` goes through its own `AT-POS`
    /// (`AT-KEY` for a subscript by keys).
    // Cost: as `instance_has_user_at_pos`.
    pub(super) fn is_read_by_own_method(&mut self, target: &Value, is_positional: bool) -> bool {
        if is_positional {
            reads_through_at_pos(target) || self.instance_has_user_at_pos(target)
        } else {
            self.instance_has_own_method(target, "AT-KEY")
        }
    }

    /// Whether an element below the first dimension is read by its own method:
    /// a role mixed into a value makes it one only when it is `Positional`.
    // Cost: as `instance_has_user_at_pos`, or one type check for a mixin.
    pub(super) fn element_is_read_by_own_method(
        &mut self,
        element: &Value,
        is_positional: bool,
    ) -> bool {
        match element.view() {
            ValueView::Instance { .. } => self.is_read_by_own_method(element, is_positional),
            ValueView::Mixin(..) => is_positional && self.type_matches_value("Positional", element),
            _ => false,
        }
    }

    /// `target[dim; ...]` (`target{dim; ...}`) of an object
    /// [`Self::is_read_by_own_method`] names.
    // Cost: O(E * d) method calls, E = selected leaves, d = dimensions.
    pub(super) fn multi_dim_read_by_own_method(
        &mut self,
        target: &Value,
        dims: &[Value],
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        let is_slice = dims.iter().any(dim_is_read_slice);
        if is_positional && !is_slice {
            return self.try_compiled_method_or_interpret(target.clone(), "AT-POS", dims.to_vec());
        }
        let mut leaves = Vec::new();
        self.collect_leaves_by_own_method(target, dims, is_positional, &mut leaves)?;
        if !is_slice {
            return Ok(leaves.pop().unwrap_or(Value::NIL));
        }
        Ok(Value::array(leaves))
    }

    /// [`Self::multi_dim_read_by_own_method`] for the subscript as a whole:
    /// one by keys is a slice before 6.e, whatever its dimensions.
    // Cost: as `multi_dim_read_by_own_method`.
    pub(super) fn multi_dim_subscript_by_own_method(
        &mut self,
        target: &Value,
        dims: &[Value],
        is_positional: bool,
    ) -> Result<Value, RuntimeError> {
        let read = self.multi_dim_read_by_own_method(target, dims, is_positional)?;
        if assoc_multislice(is_positional) && !dims.iter().any(dim_is_read_slice) {
            return Ok(Value::array(vec![read]));
        }
        Ok(read)
    }

    /// The leaves that `dims` select in `target`, in order.
    // Cost: as `multi_dim_read_by_own_method`.
    fn collect_leaves_by_own_method(
        &mut self,
        target: &Value,
        dims: &[Value],
        is_positional: bool,
        leaves: &mut Vec<Value>,
    ) -> Result<(), RuntimeError> {
        let [dim, rest @ ..] = dims else {
            leaves.push(target.clone().into_deref());
            return Ok(());
        };
        let held = target.deref_container();
        let target = held.descalarize();
        if !self.is_read_by_own_method(target, is_positional) {
            let below = match not_associative(target, dims) {
                Some(refused) if !is_positional => refused,
                _ => self.multi_dim_index_read(target, dims)?,
            };
            match below.view() {
                ValueView::Array(items, ..) if dims.iter().any(dim_is_read_slice) => {
                    leaves.extend(items.iter().cloned());
                }
                _ => leaves.push(below),
            }
            return Ok(());
        }
        let method = if is_positional { "AT-POS" } else { "AT-KEY" };
        for index in self.indices_of_own_dimension(target, dim, is_positional)? {
            let element =
                self.try_compiled_method_or_interpret(target.clone(), method, vec![index])?;
            self.collect_leaves_by_own_method(&element, rest, is_positional, leaves)?;
        }
        Ok(())
    }

    /// The indices or keys that `dim` names in `target`: its `elems` or `keys`
    /// tell what `*` and `*-1` are.
    // Cost: O(n), n = the indices, plus one `elems` or `keys` where needed.
    fn indices_of_own_dimension(
        &mut self,
        target: &Value,
        dim: &Value,
        is_positional: bool,
    ) -> Result<Vec<Value>, RuntimeError> {
        let elems = |vm: &mut Self| -> Result<i64, RuntimeError> {
            let elems = vm.try_compiled_method_or_interpret(target.clone(), "elems", Vec::new())?;
            Ok(i64::from(crate::runtime::to_int(&elems)).max(0))
        };
        let plain = normalize_multidim_dim(dim);
        if matches!(plain.view(), ValueView::Whatever) {
            if is_positional {
                return Ok((0..elems(self)?).map(Value::int).collect());
            }
            let keys = self.try_compiled_method_or_interpret(target.clone(), "keys", Vec::new())?;
            self.reify_map_grep_seq(&keys)?;
            return Ok(crate::runtime::value_to_list(&keys));
        }
        // `1..*` ends with the object.
        if dim.is_range()
            && crate::runtime::utils::expand_unbounded_range_dim(dim, 0).is_some()
            && let Some(indices) =
                crate::runtime::utils::expand_unbounded_range_dim(dim, elems(self)? as usize)
        {
            return Ok(indices);
        }
        let named = match plain.view() {
            ValueView::Array(items, ..) => items.to_vec(),
            _ => vec![plain.clone()],
        };
        let mut indices = Vec::with_capacity(named.len());
        for index in named {
            if !matches!(index.view(), ValueView::Sub(_)) {
                indices.push(index);
                continue;
            }
            let len = elems(self)?;
            let computed = self.eval_whatever_code_index(&index, len).unwrap_or(index);
            match normalize_multidim_dim(&computed).view() {
                ValueView::Array(items, ..) => indices.extend(items.iter().cloned()),
                _ => indices.push(computed),
            }
        }
        Ok(indices)
    }

    /// `target[dim; ...] = value` (`target{dim; ...} = value`) through the
    /// object's own methods, or `None` for a target without them and for a
    /// slice. By indices it is one `ASSIGN-POS`; by keys the last level stores.
    // Cost: O(d) method calls, d = dimensions.
    pub(super) fn multi_dim_store_by_own_method(
        &mut self,
        target: &Value,
        dims: &[Value],
        value: &Value,
        is_positional: bool,
    ) -> Result<Option<Value>, RuntimeError> {
        let held = target.deref_container();
        let target = held.descalarize();
        let [walked @ .., last] = dims else {
            return Ok(None);
        };
        if dims.iter().any(|dim| {
            matches!(
                normalize_multidim_dim(dim).view(),
                ValueView::Whatever | ValueView::Array(..) | ValueView::Sub(..)
            )
        }) {
            return Ok(None);
        }
        if is_positional {
            if !self.instance_has_own_method(target, "ASSIGN-POS") {
                return Ok(None);
            }
            let mut args = dims.to_vec();
            args.push(value.clone());
            return self
                .try_compiled_method_or_interpret(target.clone(), "ASSIGN-POS", args)
                .map(Some);
        }
        if !self.instance_has_own_method(target, "AT-KEY") {
            if matches!(target.view(), ValueView::Instance { .. })
                && !self.type_matches_value("Associative", target)
            {
                return Err(RuntimeError::new(format!(
                    "Type {} does not support associative indexing.",
                    crate::value::what_type_name(target)
                )));
            }
            return Ok(None);
        }
        // The subscript is a slice before 6.e, which takes a list's first value.
        let value = match value.view() {
            ValueView::Array(items, ..) if assoc_multislice(is_positional) => {
                items.get(0).cloned().unwrap_or(Value::NIL)
            }
            _ => value.clone(),
        };
        let mut level = target.clone();
        for key in walked {
            level = self.try_compiled_method_or_interpret(level, "AT-KEY", vec![key.clone()])?;
        }
        self.try_compiled_method_or_interpret(
            level.into_deref(),
            "ASSIGN-KEY",
            vec![last.clone(), value],
        )
        .map(|stored| Some(Value::array(vec![stored])))
    }
}
