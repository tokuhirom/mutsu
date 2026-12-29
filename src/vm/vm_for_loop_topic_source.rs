//! Which variable a `for` loop's topic stands for (`topic_source_var`).

use super::*;

/// The list `for ELEMENT { }` iterates (`OpCode::ForElementSource`).
///
/// A container is one item whatever it holds: the element's cell, or the
/// deferred token of a missing element, which the first write creates. So is
/// an itemized value. A cell holding a `:=`-bound bare value is no container
/// to the program, so its value decides.
// Cost: O(1), O(e) for a row of a shaped array, e = its elements.
pub(super) fn element_loop_source(element: Value) -> Value {
    let one_item = match element.view() {
        ValueView::ContainerRef(_) => {
            if element.is_immutable_element() {
                return element_loop_source(element.without_readonly_cell());
            }
            // A Slip is spliced into the list even from inside a container.
            let held = element.deref_container();
            // The row of a multi-dimensional shaped array is bound in its slot,
            // not held in a container (#19282).
            if matches!(held.view(), ValueView::Slip(_))
                || crate::value::shaped_array::is_row_view(&held)
            {
                return element_loop_source(held);
            }
            true
        }
        ValueView::HashEntryRef { .. } | ValueView::Scalar(_) => true,
        // The loop runs over the row's own elements, so it binds their cells.
        ValueView::Array(row, _)
            if row.row_view && !crate::value::shaped_array::shaped_array_has_rows(&element) =>
        {
            return Interpreter::array_element_cells(&element).map_or(element, Value::array);
        }
        ValueView::Array(_, kind) => kind.is_itemized(),
        ValueView::Seq(body) => body.view().is_item(),
        _ => false,
    };
    if one_item {
        Value::array(vec![element])
    } else {
        element
    }
}

impl Interpreter {
    /// The list `for x { }` iterates for a sigilless `x`, whose tagged read is
    /// `read`: one item, the container, when `x` is bound to a Scalar; what `x`
    /// is bound to otherwise.
    // Cost: O(l) for the by-name slot fallback, l = frame locals; O(1) else.
    pub(super) fn sigilless_loop_source(&self, code: &CompiledCode, read: &Value) -> Value {
        let ValueView::VarRef { name, value, .. } = read.view() else {
            return read.clone();
        };
        let value = value.clone();
        let name = name.resolve();
        let bound = read
            .varref_slot()
            .map(|slot| slot as usize)
            .or_else(|| self.find_local_slot(code, &name))
            .and_then(|slot| self.locals.get(slot).cloned())
            .or_else(|| self.free_scalar_binding(&name, crate::symbol::Symbol::intern(&name)));
        let is_item = |v: &Value| match v.view() {
            ValueView::Scalar(_) => true,
            ValueView::Array(_, kind) => kind.is_itemized(),
            ValueView::Hash(_) => v.hash_is_itemized(),
            ValueView::Seq(body) => body.view().is_item(),
            _ => false,
        };
        let is_aggregate = |v: &Value| {
            matches!(
                v.view(),
                ValueView::Array(..) | ValueView::Hash(_) | ValueView::Seq(_)
            )
        };
        if let Some(cell) = bound.filter(|v| {
            v.is_container_ref()
                && !v.is_immutable_element()
                && !self.name_is_readonly_binding(&name)
        }) {
            let held = cell.deref_container();
            // A Slip is spliced into the list even from inside a container.
            if matches!(held.view(), ValueView::Slip(_)) {
                return held;
            }
            // A capture boxes the binding of `my \x = @a` too: that cell is no
            // Scalar of the program, and its aggregate is not itemized.
            // So is that of an object which takes a store itself (`class A is
            // Array`), which nothing decided to be a container.
            let bare =
                is_aggregate(&held) || super::vm_check_read_only_binding::boxes_bare_object(&cell);
            if !bare || is_item(&value) {
                return Value::array(vec![cell]);
            }
            if value.is_container_ref() {
                return element_loop_source(held);
            }
        }
        element_loop_source(value)
    }

    /// Does the loop's tagged source still hold `item` itself?
    ///
    /// An `@`/`%`/`&`/`$`-tagged source (an array, a hash's values, a
    /// dereferenced container) is a container OF the items and always
    /// qualifies; the per-element routing decides the rest. A bare name is a
    /// scalar variable, and the topic is that variable's container only while
    /// the variable holds the item: when the scalar holds a list the loop
    /// flattens, the items are the list's elements, not the scalar (#19609).
    // Cost: O(l) for the by-name slot lookup, l = frame locals; O(1) compare.
    pub(super) fn scalar_loop_source_holds_item(
        &self,
        code: &CompiledCode,
        source: &str,
        item: &Value,
    ) -> bool {
        if source.starts_with(['@', '%', '&', '$']) {
            return true;
        }
        let current = match self.find_local_slot(code, source) {
            Some(slot) => self.locals.get(slot).map(Value::deref_container),
            None => self
                .get_env_with_main_alias(source)
                .map(|v| v.deref_container()),
        };
        let item = item.deref_container();
        current.is_none_or(|v| {
            v.same_binding(&item) || crate::value::identity::values_identical(&v, &item)
        })
    }

    /// `for $_ { ... }`: make the enclosing `$_`, which holds the loop's one
    /// item, a shared cell and answer it, so that the loop's topic is that
    /// very container. `None` when the source is something else, the body
    /// cannot tell, or the enclosing topic is no container or already one.
    // Cost: O(1), one allocation; O(l) to find the topic's slot, l = frame
    // locals.
    pub(super) fn outer_topic_cell(
        &mut self,
        code: &CompiledCode,
        spec: &crate::opcode::ForLoopSpec,
        source: Option<&str>,
        items: &[Value],
        outer: &mut Option<Value>,
        outer_local: &mut Option<super::vm_for_loop_body::SavedLoopTopic>,
    ) -> Option<Value> {
        let ([item], Some("_"), Some(held)) = (items, source, outer.as_ref()) else {
            return None;
        };
        if !spec.owns_topic
            || spec.topic_alias_unobservable
            || held.is_container_ref()
            || held.is_varref()
            || held.is_proxy_value()
            || matches!(held.view(), ValueView::HashEntryRef { .. })
            || self.outer_topic_readonly(source, items, outer.as_ref())
            || !(held.same_binding(item) || crate::value::identity::values_identical(held, item))
        {
            return None;
        }
        let cell = Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
            held.clone(),
        )));
        // The type `$_` was declared with is lifted for the loop; the cell is
        // the declared variable, which keeps it.
        let declared_type = outer_local
            .as_ref()
            .and_then(|saved| saved.declared_type.clone());
        let lifted = declared_type.is_some();
        if lifted {
            self.set_var_type_constraint("_", declared_type);
        }
        self.type_fresh_topic_cell(&cell, "_", None);
        if lifted {
            self.set_var_type_constraint("_", None);
        }
        if let Some(slot) = self.find_topic_local_slot(code) {
            self.locals[slot] = cell.clone();
        }
        self.env_mut()
            .insert_sym(crate::symbol::wk::topic(), cell.clone());
        *outer = Some(cell.clone());
        if let Some(super::vm_for_loop_body::SavedLoopTopic { value, .. }) = outer_local {
            *value = cell.clone();
        }
        Some(cell)
    }

    /// Whether the loop's one item is what the read-only `$p` of `for $p { }`
    /// holds without a Scalar (the parameter `Int $p`): a value with no
    /// container around it. An Iterable there gives its elements instead.
    // Cost: O(l) for the by-name slot lookup, l = frame locals.
    pub(super) fn is_bare_variable_item(
        &self,
        code: &CompiledCode,
        spec: &crate::opcode::ForLoopSpec,
        source: Option<&str>,
        items: &[Value],
    ) -> bool {
        let ([item], Some(name)) = (items, source.and_then(|s| s.strip_prefix('$'))) else {
            return false;
        };
        if !spec.scalar_list_source
            || item.is_container_ref()
            || !self.name_is_readonly_binding(name)
        {
            return false;
        }
        let held = match self.find_local_slot(code, name) {
            Some(slot) => self.locals.get(slot).cloned(),
            None => self.get_env_with_main_alias(name),
        };
        held.is_some_and(|held| {
            !held.is_container_ref()
                && (held.same_binding(item)
                    || crate::value::identity::values_identical(&held, item))
        })
    }

    /// Whether the loop's one item is the enclosing `$_`, and that refuses an
    /// assignment.
    // Cost: O(1).
    pub(super) fn outer_topic_readonly(
        &self,
        source: Option<&str>,
        items: &[Value],
        outer: Option<&Value>,
    ) -> bool {
        source == Some("_")
            && self.name_is_readonly_binding_for("_", Some(crate::symbol::wk::topic()))
            && matches!((items, outer), ([item], Some(held))
                if held.same_binding(item)
                    || crate::value::identity::values_identical(held, item))
    }
}
