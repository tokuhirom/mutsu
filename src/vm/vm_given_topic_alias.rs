//! `given $x { ... }` / `with $x { ... }`: the body's `$_` is bound to `$x`'s
//! container, the way rakudo binds a topicalizer's topic (#19585).

use super::*;

impl Interpreter {
    /// The container `$_` is bound to (the variable, element or entry a `for`
    /// or `given` handed it), for a call of `method` that vivifies an undefined
    /// receiver: `.push(5) for @a[0]` stores the new array in the element.
    /// The same for a scalar variable whose element methods (`ASSIGN-POS`,
    /// `ASSIGN-KEY`) replace what it holds, when it shares its container: an
    /// `is rw` parameter, a `:=` alias, a sigilless name.
    // Cost: O(1).
    pub(super) fn receiver_to_vivify(
        &self,
        code: &CompiledCode,
        slot: Option<u32>,
        name: &str,
        method: &str,
    ) -> Option<Value> {
        let is_topic = name == "_";
        if !crate::compile_shared::writes_undefined_receiver_binding(method)
            || !is_topic
                && (crate::compile_shared::appends_elements(method)
                    || name.is_empty()
                    || name.starts_with(['@', '%', '&'])
                    || self.check_readonly_for_modify(name).is_err())
        {
            return None;
        }
        let topic = match slot.filter(|slot| (*slot as usize) < code.locals.len()) {
            Some(slot) => self.locals.get(slot as usize),
            None if is_topic => self.env().get_sym(crate::symbol::wk::topic()),
            None => self.env().get(name),
        };
        topic
            .filter(|topic| {
                topic.is_container_ref()
                    || !is_topic && matches!(topic.view(), ValueView::HashEntryRef { .. })
            })
            .cloned()
            .map(Self::bound_container)
    }

    /// Before a `given $_` / `with $_` that binds its topic by name sets the
    /// outer one aside: turn the element `$_` is bound to by value into a
    /// container, for a body that may keep it
    /// ([`Self::given_topic_alias_cell`] then finds the container).
    // Cost: O(1).
    pub(super) fn capture_tagged_topic_element(&mut self, code: &CompiledCode, topic: &Value) {
        let names_topic = matches!(
            self.topic_state.container_ref_var,
            Some((name, slot, _)) if name == crate::symbol::wk::topic()
                && slot.is_none_or(|slot| slot == u32::MAX)
        );
        if names_topic && self.topic_is_bound_element(code) && code.hands_on_containers_to_code() {
            self.capture_topic_element(code, topic);
        }
    }

    /// The shared cell `$_` binds to for a `given`/`with` whose topic is the
    /// bare scalar variable `source` (the `TagContainerRef` name, with its
    /// compile-time `source_slot`), or `None` to keep binding the topic's
    /// value.
    ///
    /// With the cell as the topic, every write through `$_` reaches `$x`
    /// without a by-name writeback: a sigilless parameter `$_` is passed to
    /// (`bump($_)` relays the cell), a closure or a thread that captured `$_`,
    /// and a nested topicalizer. Only a plain, writable local scalar takes
    /// this route; `excluded` covers the shapes whose writeback is the
    /// element/pointy/read-only machinery's job.
    // Cost: O(1) — the slot is the compile-time one; a first promotion boxes
    // the slot's value into a cell (one allocation), later ones reuse it.
    pub(super) fn given_topic_alias_cell(
        &mut self,
        code: &CompiledCode,
        topic: &Value,
        source: Option<&str>,
        source_slot: Option<u32>,
        excluded: bool,
    ) -> Option<Value> {
        if excluded {
            return None;
        }
        let source = source?;
        // An enclosing topic that is a container already (`for @a { .push(5)
        // without $_ }`) is the inner topic too.
        let own_slot = source_slot.filter(|slot| *slot != u32::MAX);
        if source == "_"
            && let Some(outer) = match own_slot {
                Some(slot) => self.locals.get(slot as usize),
                None => self.env().get_sym(crate::symbol::wk::topic()),
            }
            && outer.is_container_ref()
            && given_source_holds(outer, topic)
        {
            return Some(outer.clone());
        }
        // The element a `.map` or `.grep` bound to `$_` by value: a body that
        // may keep the topic's container gets the element's own.
        if source == "_"
            && own_slot.is_none()
            && self.topic_is_bound_element(code)
            && code.hands_on_containers_to_code()
        {
            return self.capture_topic_element(code, topic);
        }
        // A dynamic variable's binding is a shared cell from its declaration on,
        // and its name answers it from any frame.
        if source.starts_with('*') {
            return self.get_env_with_main_alias(source).filter(|held| {
                held.is_container_ref()
                    && !held.is_immutable_element()
                    && given_source_holds(held, topic)
            });
        }
        // A plain `$x` lexical: no sigil other than the scalar's (the
        // compiler stores scalars bare), no twigil. An outer topic counts when
        // it is a `$_` parameter, a local with a declared type (#24130).
        if source.is_empty()
            || (source == "_" && source_slot.is_none_or(|slot| slot == u32::MAX))
            || source.starts_with("__")
            || source.starts_with(['@', '%', '!', '.', '*', '?', '^', '='])
            || source.starts_with("&!")
        {
            return None;
        }
        let Some(slot) = source_slot.filter(|s| *s != u32::MAX) else {
            if crate::qualified::is_qualified_str(source) {
                return None;
            }
            // A `:=`-bound non-Scalar keeps its binding (see below, #21428),
            // read as `ItemizeVar` reads it (`itemize_var_reads_bound_decont`).
            if let Some(current) = self
                .env()
                .get(source)
                .cloned()
                .filter(|v| Self::binding_reads_bound_decont(v) && given_source_holds(v, topic))
            {
                return Some(current);
            }
            if self.name_is_readonly_binding_for(source, crate::symbol::Symbol::lookup(source)) {
                return None;
            }
            // Not a local of this frame: an enclosing routine's lexical, seen
            // through the env. Its container is that env entry, promoted to a
            // shared cell in place (as `substr-rw` on a captured outer does).
            if !self
                .get_env_with_main_alias(source)
                .is_some_and(|v| given_source_holds(&v, topic))
            {
                return None;
            }
            let cell = self.capture_outer_scalar_cell(source)?;
            self.type_fresh_topic_cell(&cell, source, None);
            return Some(cell);
        };
        if code.locals.get(slot as usize).map(String::as_str) != Some(source) {
            return None;
        }
        // The slot's pre-interned name is the symbol a by-text lookup of
        // `source` would find, so the two checks below need no lookup.
        let sym = code.locals_sym.get(slot as usize).copied();
        if sym.map_or_else(
            || crate::qualified::is_qualified_str(source),
            crate::qualified::is_qualified,
        ) {
            return None;
        }
        // A `:=`-bound non-Scalar (`my $y := 1..3`) has no Scalar to alias:
        // its binding is the bound-decont holder (ADR-0097 §19), and the
        // topic takes that binding, so `my @a = $_` flattens it as it does
        // `$y` (#21428). Boxing it into a shared cell would make `$_` a
        // Scalar; the holder keeps the binding's own read-only refusal.
        if given_source_holds(&self.locals[slot as usize], topic)
            && Self::binding_reads_bound_decont(&self.locals[slot as usize])
        {
            return Some(self.locals[slot as usize].clone());
        }
        // A read-only binding (`sub f($x) { given $x { ... } }`) keeps the
        // value topic, whose read-only mark makes `$_ = ...` die as it should.
        if self.name_is_readonly_binding_for(
            source,
            sym.or_else(|| crate::symbol::Symbol::lookup(source)),
        ) {
            return None;
        }
        // The tag must describe this topic (see `given_source_holds`).
        if !given_source_holds(&self.locals[slot as usize], topic) {
            return None;
        }
        // A sigilless binding (`\o`) is a container exactly when its slot
        // already holds the caller's shared cell (the raw-parameter bind boxes
        // it there). A slot holding a plain value was bound to a value, so the
        // topic is that value: boxing would resolve `\o`'s alias root, which
        // names the CALLER's variable (`$_` of a `map` block), in this frame
        // and capture an unrelated `$_`.
        if crate::runtime::term_names::term_spelling(source).is_some()
            && !self.locals[slot as usize].is_container_ref()
            && !self.locals[slot as usize].is_missing_element()
        {
            return None;
        }
        // `$x := %h<k>` for an entry that is not there yet: the topic is that
        // entry, which a write through `$_` makes.
        if matches!(
            self.locals[slot as usize].view(),
            ValueView::HashEntryRef { .. }
        ) {
            return Some(self.locals[slot as usize].clone());
        }
        let cell = self.capture_rw_arg_cell(code, source, topic.clone(), Some(slot));
        if !cell.is_container_ref() {
            return None;
        }
        self.type_fresh_topic_cell(&cell, source, Some((code, slot)));
        Some(cell)
    }

    /// The container a writable scalar parameter (`pointy_rw`) is bound
    /// to (`given $x -> $v is rw`): a write through either name is then seen
    /// through the other at once. `None` when the parameter holds the value.
    // Cost: O(1).
    pub(super) fn pointy_topic_container(pointy_rw: bool, topic: &Value) -> Option<Value> {
        (pointy_rw && Self::holds_container(topic)).then(|| topic.clone())
    }

    /// The value a read-only scalar parameter (`given %h<k> -> $v`) is bound to.
    /// An element that is not there yet reads as the value it would have: the
    /// parameter bound to the element itself would create it.
    // Cost: O(k), k = the levels of a missing element's path; O(1) otherwise.
    pub(super) fn pointy_topic_value(topic: &Value) -> Value {
        match topic.view() {
            ValueView::HashEntryRef { .. } => topic.hash_entry_read(),
            _ => topic.clone().into_deref(),
        }
    }

    /// Whether `topic` is a location a parameter can be bound to: a cell, an
    /// element still to be made, or a `Proxy`.
    // Cost: O(1).
    pub(super) fn holds_container(topic: &Value) -> bool {
        topic.is_proxy_value()
            || matches!(
                topic.view(),
                ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
            )
    }

    /// The topic of `given $x<a>[0]` while `$x` still holds `Any`, and of
    /// `given @a[0]` for a typed `@a`: the deferred element a write through `$_` creates, `$x`'s own container
    /// included. The root is on the stack top (`GetLocalDeferred` leaves a
    /// cell there only for a variable holding `Any`) and is replaced by that
    /// topic. So is any element of a plain Array or Hash whose container the
    /// body can observe (`observed`).
    /// `false` leaves the stack alone.
    // Cost: O(k), k = path length.
    pub(super) fn push_vivifying_element_topic(
        &mut self,
        path: &[(Value, bool)],
        observed: bool,
    ) -> Result<bool, RuntimeError> {
        let one_item = path.iter().all(|(_, positional)| *positional) && {
            let root = self.stack.last().cloned();
            self.is_one_item_container(root.as_ref())
        };
        let root = self.stack.last();
        // An element with a declared type is the topic as its container,
        // which checks what `$_` is assigned.
        let typed = path.len() == 1 && self.bound_container_element_constraint(root).is_some();
        let element =
            observed && root.is_some_and(holds_containers) && path.iter().all(names_one_element);
        if !typed && !element && !one_item && !root.is_some_and(holds_undefined_container) {
            return Ok(false);
        }
        for (depth, (index, positional)) in path.iter().enumerate() {
            self.stack.push(index.clone());
            let last = depth + 1 == path.len();
            if last && observed && self.take_bare_element_topic(*positional)? {
                return Ok(true);
            }
            self.exec_index_autovivify_lazy_op(last, *positional)?;
        }
        let element = self.stack.pop().unwrap_or(Value::NIL);
        let read = match element.view() {
            ValueView::HashEntryRef { .. } => element.hash_entry_read(),
            _ => element.deref_container(),
        };
        self.stack.push(read);
        self.topic_state.element_topic_cell = Some(element);
        Ok(true)
    }

    /// Replace a List, a Range or a Map and the index on top of the stack by the element
    /// they name when that is a value in no container (`given (1, 2)[0]`), and
    /// have the topicalizer bind `$_` to a cell that refuses a store. `false`
    /// with nothing changed for anything else.
    // Cost: O(1).
    pub(super) fn take_bare_element_topic(
        &mut self,
        positional: bool,
    ) -> Result<bool, RuntimeError> {
        let [.., target, index] = self.stack.as_slice() else {
            return Ok(false);
        };
        let holder = target.deref_container();
        let index = index.deref_container();
        let element = match holder.descalarize().view() {
            ValueView::Array(items, kind) if positional && kind.is_immutable_list() => index
                .as_int()
                .and_then(|i| usize::try_from(i).ok())
                .and_then(|i| items.get(i).cloned()),
            ValueView::Hash(items)
                if !positional && items.declared_type.as_deref() == Some("Map") =>
            {
                match index.view() {
                    ValueView::Str(key) => items.get(key.as_str()).cloned(),
                    _ => None,
                }
            }
            _ if positional
                && holder.descalarize().is_range()
                && index.as_int().is_some_and(|i| i >= 0) =>
            {
                self.exec_index_op_with_positional(true)?;
                let element = self.stack.last().cloned().unwrap_or(Value::NIL);
                if !element.is_nil() {
                    self.topic_state.element_topic_cell = Some(Value::bound_element(element));
                }
                return Ok(true);
            }
            _ => None,
        };
        let Some(element) = element else {
            return Ok(false);
        };
        if Self::holds_container(&element) {
            return Ok(false);
        }
        self.stack.truncate(self.stack.len() - 2);
        self.stack.push(element.clone());
        self.topic_state.element_topic_cell = Some(Value::bound_element(element));
        Ok(true)
    }

    /// Refuse a value the attribute behind `given $!x` does not accept, before
    /// it is assigned to `$_`.
    // Cost: O(1) for a topic that is no attribute; else one type check.
    pub(super) fn check_topic_attribute_type(&mut self, val: &Value) -> Result<(), RuntimeError> {
        let Some(source) = self.topic_state.topic_source_var.clone() else {
            return Ok(());
        };
        if Self::attr_twigil_base(&source).is_none() {
            return Ok(());
        }
        self.check_topic_source_type(&source, val)
    }

    /// Refuse a value the declared type of the scalar `source` does not accept.
    // Cost: O(1) lookups; plus one type check for a typed scalar.
    pub(super) fn check_topic_source_type(
        &mut self,
        source: &str,
        val: &Value,
    ) -> Result<(), RuntimeError> {
        let ty = match self.scalar_attr_store_constraint(source, None) {
            Some(ty) => ty,
            None => match loan_env!(self, var_type_constraint(source)) {
                Some(ty) => ty,
                None => return Ok(()),
            },
        };
        let val = val.deref_container();
        if val.is_nil() || self.declared_type_accepts(&ty, &val)? {
            return Ok(());
        }
        Err(self.typecheck_assignment_failure(&ty, &val, Some(&format!("${source}"))))
    }

    /// The declared type of the container `$_` is bound to.
    // Cost: O(1).
    pub(super) fn topic_cell_type(&self) -> Option<String> {
        Self::held_cell_type(self.env().get("_")?)
    }

    /// The declared type of the container that `held`, what a slot or an env
    /// entry holds, is: what a `Nil` assigned through an alias resets to.
    // Cost: O(1).
    pub(super) fn held_cell_type(held: &Value) -> Option<String> {
        let ValueView::ContainerRef(cell) = held.view() else {
            return None;
        };
        crate::value::lookup_cell_constraint_unless_trivial(&cell).map(|c| c.ty.to_string())
    }

    /// Give the cell of `given $_` the type of the outer `$_`
    /// (`sub f(Int $_ is copy) { given $_ { $_ = 'a' } }`, #24130), which the
    /// block's own topic took out of the scope.
    // Cost: O(1).
    pub(super) fn type_outer_topic_cell(&mut self, cell: &Value, outer_type: Option<&String>) {
        if let ValueView::ContainerRef(container) = cell.view()
            && let Some(outer_type) = outer_type
            && crate::value::lookup_container_constraint(&container).is_none()
        {
            self.seed_container_cell_constraint(&container, "_", Some(outer_type.clone()));
        }
    }

    /// Give the cell a topic aliases the declared type of its variable, which
    /// a write through `$_` has to obey (`my Int $x; given $x { $_ = 'a' }`).
    /// `slot` is the variable's slot when it is a local of the running code.
    // Cost: O(1) for a cell that has a type; else one lookup of the
    // variable's declared type.
    pub(super) fn type_fresh_topic_cell(
        &mut self,
        cell: &Value,
        source: &str,
        slot: Option<(&CompiledCode, u32)>,
    ) {
        let ValueView::ContainerRef(container) = cell.view() else {
            return;
        };
        if crate::value::lookup_container_constraint(&container).is_some() {
            return;
        }
        match slot {
            Some((code, slot)) => {
                self.register_slot_cell_constraint(code, Some(slot), cell, source);
            }
            None => self.register_container_cell_constraint_for_name(cell, source),
        }
    }
}

/// Whether `value` is an Array or a Hash, whose elements are containers.
// Cost: O(1).
fn holds_containers(value: &Value) -> bool {
    let value = value.deref_container();
    match value.descalarize().view() {
        ValueView::Array(_, kind) => kind.is_real_array(),
        ValueView::Hash(data) => data.declared_type.as_deref() != Some("Map"),
        _ => false,
    }
}

/// Whether the subscript `index` names one element, not a slice.
// Cost: O(1).
fn names_one_element((index, positional): &(Value, bool)) -> bool {
    let index = index.deref_container();
    match index.view() {
        ValueView::Int(_) | ValueView::Str(_) | ValueView::Bool(_) => true,
        ValueView::Sub(_) => *positional,
        _ => false,
    }
}

/// Whether `value` is the cell of a variable nothing was assigned to, or the
/// place of an element that does not exist yet (bare, or in the cell of a
/// variable bound to it).
// Cost: O(1), for such an element O(k), k = length of its path.
pub(super) fn holds_undefined_container(value: &Value) -> bool {
    let ValueView::ContainerRef(cell) = value.view() else {
        return value.is_missing_element();
    };
    if cell.load().is_missing_element() {
        return true;
    }
    let (is_any, is_type) = {
        let held = cell.lock().unwrap_or_else(|e| e.into_inner());
        (
            held.is_any_type_object(),
            matches!(held.view(), ValueView::Package(_)),
        )
    };
    is_any || (is_type && crate::value::lookup_cell_constraint_unless_trivial(&cell).is_some())
}

/// Whether the source variable's current content is the topic value
/// itself: the `TagContainerRef` names where the topic was read from, and
/// a tag that does not describe this topic (a Proxy, or a stale tag from
/// an earlier expression) must not redirect `$_` to that variable.
// Cost: O(1) for an identical allocation or immediate; a value type's
// structural comparison otherwise.
pub(super) fn given_source_holds(current: &Value, topic: &Value) -> bool {
    if current.is_proxy_value() {
        return false;
    }
    let current = if matches!(current.view(), ValueView::HashEntryRef { .. }) {
        current.hash_entry_read()
    } else if current.is_container_ref() {
        current.deref_container()
    } else {
        current.clone()
    };
    let topic = if topic.is_container_ref() {
        topic.deref_container()
    } else {
        topic.clone()
    };
    current.same_binding(&topic) || crate::value::identity::values_identical(&current, &topic)
}
