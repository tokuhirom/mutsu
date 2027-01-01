//! The fast lane for `$obj.attr = value` through a plain generated `is rw`
//! accessor of a `$` attribute.
//!
//! The assignment compiles to `CallFunc __mutsu_assign_method_lvalue` with the
//! invocant, the method name, its (empty) argument list, the value and the
//! target variable's name. The general call ladder resolves that name as a
//! routine (light-call caches, lexical overrides, the native routine table,
//! the carrier bookkeeping) before it reaches the builtin, and the builtin
//! then walks some twenty lvalue shapes (type-object lvalues, wrapped and
//! private methods, raw invocants, CStruct fields, `AT-POS`/`AT-KEY`, built-in
//! `rw` rows, class-level attributes, Proxy subclasses, delegation, FALLBACK)
//! before the accessor store. Together that is ~30k instructions for one
//! attribute write (Timezones::ZoneInfo's `$tmp.year = ...`), where Rakudo
//! assigns into the attribute's container.
//!
//! For an instance whose class's generated public accessor wins dispatch for
//! the name, with nothing wrapped and a plain value to store, every one of
//! those shapes declines, so this lane checks exactly that and stores the
//! value with the same type check and itemization the builtin's accessor
//! branch uses (`assign_method_lvalue_with_values`). Anything else falls
//! through to the general call unchanged.

use crate::opcode::CompiledCode;
use crate::runtime::Interpreter;
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// Method names the builtin answers before it ever looks at an accessor:
/// element accessors, aggregate views, `substr-rw` and the built-in `rw`
/// method rows (`method_table::lvalue`).
// Cost: O(r), r = built-in lvalue rows (a fixed handful).
fn assign_lane_excluded_name(method: &str) -> bool {
    matches!(
        method,
        "AT-POS" | "AT-KEY" | "hash" | "list" | "array" | "substr-rw"
    ) || method.starts_with('!')
        || method.starts_with('^')
        || crate::qualified::is_qualified_str(method)
        || crate::builtins::method_table::has_lvalue_row(method)
}

/// Whether `value` is a plain item the accessor store keeps as it is: no
/// container, Proxy, aggregate, lazy list or `Nil` (each of which the
/// builtin treats specially on the way in). A type object, an enum value and
/// a routine or block are items like any other.
// Cost: O(1).
fn plain_store_value(value: &Value) -> bool {
    match value.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Str(_)
        | ValueView::Bool(_)
        | ValueView::Rat(..)
        | ValueView::FatRat(..)
        | ValueView::BigRat(..)
        | ValueView::Complex(..)
        | ValueView::Package(_)
        | ValueView::Enum { .. }
        | ValueView::Sub(_) => true,
        ValueView::Instance { .. } => !value.is_proxy_value(),
        _ => false,
    }
}

/// Whether an attribute's slot that holds `current` takes a plain store, and
/// if so whether the store goes through a cell: the attribute's own container
/// once something asked for it (`.VAR`, an `is rw` argument, `{ $o.x = 5 }`,
/// whose value is that container) or the one a `:=` bound. `None` for a Proxy,
/// a deferred hash entry, a value share (which a store replaces), a
/// readonly cell and a cell with a side edge, all of which the builtin
/// handles.
// Cost: O(1).
fn slot_takes_plain_store(
    current: &Value,
) -> Option<Option<crate::gc::Gc<crate::value::ContainerCell>>> {
    if current.is_proxy_value() {
        return None;
    }
    let ValueView::ContainerRef(cell) = current.view() else {
        return Some(None);
    };
    if current.container_ref_is_itemized() || cell.is_readonly() || cell.may_have_side_edges() {
        return None;
    }
    let held = cell.load();
    (!held.is_container_ref()
        && !held.is_proxy_value()
        && !matches!(held.view(), ValueView::HashEntryRef { .. }))
    .then(|| Some(cell.clone()))
}

impl Interpreter {
    /// Whether `method` on an instance of `class` is a generated public
    /// accessor that full dispatch would run (the fast accessor read's gate,
    /// `accessor_read_is_plain`) of an `is rw` `$` attribute or an `@`
    /// attribute, and if so its sigil and whether it declares a constraint:
    /// a type or `where` for `$` (`attr_store_has_constraint`), an element
    /// type for `@`. `None` when no lane applies. Memoized per registry
    /// generation.
    // Cost: O(1) on a memo hit; a miss costs the probes, each O(d),
    // d = MRO depth.
    fn accessor_write_plain(&mut self, class: Symbol, method: Symbol) -> Option<(char, bool)> {
        if !self.accessor_read_is_plain(class, method) {
            return None;
        }
        self.accessor_write_plain_memo(class, method, |this| {
            let cn = class.as_str();
            let name = method.as_str();
            if assign_lane_excluded_name(name) || crate::sym_in!(class, "Date" | "DateTime") {
                return None;
            }
            let attr = this.types.find_public_class_attribute(cn, name)?;
            let cn = attr.owner.as_str();
            let sigil = match attr.sigil {
                '$' if attr.is_rw => '$',
                // An `@` accessor answers the container itself, so a
                // list assignment through it refills that container
                // whether or not the attribute is `is rw`.
                '@' => '@',
                _ => return None,
            };
            Some(if sigil == '@' {
                let typed = this
                    .get_attr_type_constraint(cn, name)
                    .is_some_and(|tc| !matches!(tc.as_str(), "Mu" | "Any"));
                ('@', typed)
            } else {
                ('$', this.attr_store_has_constraint(cn, name))
            })
        })
    }

    /// `CallFunc __mutsu_assign_method_lvalue` for a plain `$obj.attr = v`
    /// (see the module docs). `None` leaves the stack as it was and lets the
    /// general call run.
    // Cost: O(1) plus the attribute's type check, on a memo hit.
    pub(super) fn try_plain_accessor_assign(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
    ) -> Option<Result<(), RuntimeError>> {
        // The longer form asks for the container the value goes into.
        const ANSWERING: u32 = crate::lvalue_call::ANSWERS_CONTAINER_ARG_INDEX as u32 + 1;
        if code.const_sym(name_idx).as_str() != crate::lvalue_call::ASSIGN_METHOD
            || !matches!(arity, 5 | ANSWERING)
        {
            return None;
        }
        let base = self.stack.len().checked_sub(arity as usize)?;
        let args = &self.stack[base..];
        // Its hints (`AssignMethodHints`) are the builtin's.
        if args.iter().skip(5).take(2).any(|hint| !hint.is_nil()) {
            return None;
        }
        // The invocant arrives as the variable's VarRef (`WrapVarRef`).
        let target = match args[0].as_varref() {
            Some((_, inner, _)) => inner.clone(),
            None => args[0].clone(),
        };
        if self.types.find_method_for(&target) {
            return None;
        }
        let target = if target.is_container_ref() {
            target.deref_container()
        } else {
            target
        };
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return None;
        };
        if target.is_proxy_value() {
            return None;
        }
        let ValueView::Str(method) = args[1].view() else {
            return None;
        };
        // Every declared accessor name was interned at its declaration.
        let method_sym = Symbol::lookup(method.as_str())?;
        let method = method_sym.as_str();
        if self.types.method_wrapped_on(class_name, method_sym)
            || !matches!(args[2].view(), ValueView::Array(items, ..) if items.is_empty())
        {
            return None;
        }
        // The builtin stores an rvalue: a variable on the right arrives as its
        // VarRef, and its own (non-itemized) cell is read through; an itemized
        // share keeps its cell (ADR-0097) and takes the general path.
        let value = args[3].as_varref().map_or(&args[3], |(_, held, _)| held);
        let value = match value.view() {
            ValueView::ContainerRef(_) if !value.container_ref_is_itemized() => {
                value.deref_container()
            }
            _ => value.clone(),
        };
        let target_var = args[4].clone();
        if !plain_store_value(&value) {
            if arity != 5 {
                return None;
            }
            if !super::vm_array_attr_clear_lane::is_empty_list_value(&value) {
                return None;
            }
            let ('@', typed) = self.accessor_write_plain(class_name, method_sym)? else {
                return None;
            };
            return self.try_array_attr_clear(
                base,
                &target,
                method_sym,
                typed,
                &value,
                &target_var,
            );
        }
        let ('$', constrained) = self.accessor_write_plain(class_name, method_sym)? else {
            return None;
        };
        let cn = class_name.as_str();
        if self.types.has_class_level_attr(cn, method) {
            return None;
        }
        // One bound to a value has no container, which the builtin refuses.
        let in_cell = {
            let map = attributes.as_map();
            let in_cell = slot_takes_plain_store(map.get(method)?)?;
            if super::vm_rw_attr_container::attr_bound_value(&map, method).is_some() {
                return None;
            }
            in_cell
        };
        if self.accessor_assign_target_refuses(&target_var, method) {
            return None;
        }
        let attributes = attributes.clone();
        // The type is the one declared beside the accessor.
        let cn = if constrained || in_cell.is_some() {
            self.first_public_accessor_owner(cn, method_sym)
                .unwrap_or(class_name)
                .as_str()
        } else {
            cn
        };
        // A container brings its own type. An attribute with neither a type
        // nor a `where` constraint has nothing to check:
        // `check_attr_store_type` would return the value.
        let checked = if let Some(cell) = &in_cell {
            match self.check_attr_cell_store(cell, cn, method, value) {
                Ok(v) => v,
                Err(e) => return Some(Err(e)),
            }
        } else if constrained {
            match self.check_attr_store_type(cn, method, '$', value) {
                Ok(v) => v,
                Err(e) => return Some(Err(e)),
            }
        } else {
            value
        };
        let stored = Self::itemize_attr_store_value('$', checked);
        if in_cell.is_some() {
            attributes.bind_attr_through(method_sym, stored.clone());
        } else {
            attributes.write_keys(vec![(method_sym, Some(stored.clone()))]);
        }
        super::vm_stats::record_dispatch_entry_outcome("accessor-store", "lane");
        self.stack.truncate(base);
        let answer = match in_cell {
            _ if arity == 5 => stored,
            Some(cell) => Value::container_ref(cell),
            None => self
                .plain_accessor_container(&target, method)
                .unwrap_or(Value::NIL),
        };
        self.stack.push(answer);
        Some(Ok(()))
    }

    /// Whether the assignment's target variable (`args[4]`) rules the lane
    /// out: a deep-readonly binding refuses the write (the builtin's first
    /// check); `self` is rebound by the builtin, and a bound attribute
    /// variable (`$!attr`/`$.attr` inside a method) is refreshed by it.
    // Cost: O(n), n = name length, plus a readonly probe and two env probes.
    pub(super) fn accessor_assign_target_refuses(&self, target_var: &Value, method: &str) -> bool {
        match target_var.view() {
            ValueView::Nil => false,
            ValueView::Str(var) => {
                let var = var.as_str();
                !var.is_empty()
                    && (var == "self"
                        || (var.starts_with("__")
                            && !var.starts_with(crate::lvalue_call::ELEMENT_TARGET_TEMP)
                            && !crate::ast::call_result::is_call_result_name(var))
                        || self.lexicals.readonly_kind(var)
                            == Some(crate::ast::ReadonlyKind::ImmutableDeep)
                        || self.attribute_variable_bound(method))
            }
            _ => true,
        }
    }

    /// Whether an attribute variable of this name (`$!name` / `$.name`) is
    /// bound in the env, which the builtin's accessor store refreshes.
    // Cost: O(n), n = name length, plus two env probes.
    fn attribute_variable_bound(&self, name: &str) -> bool {
        let mut key = String::with_capacity(name.len() + 1);
        key.push('!');
        key.push_str(name);
        if self.env().contains_key(&key) {
            return true;
        }
        key.replace_range(..1, ".");
        self.env().contains_key(&key)
    }
}
