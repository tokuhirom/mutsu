//! A type object (or `Nil`) as a `[ ]` subscript. Alone it is refused, by a
//! message that names the aggregate the way its descriptor does; in a slice or
//! a multi-dim subscript it numifies as any undefined value does.
use super::*;

/// Whether `value` is a type object or `Nil`, also in a container.
// Cost: O(1).
fn is_undefined(value: &Value) -> bool {
    value.with_deref(crate::vm::vm_var_ops::is_type_object_index)
        // An element that does not exist yet (`@k[3]`).
        || matches!(value.view(), ValueView::HashEntryRef { .. })
            && crate::vm::vm_var_ops::is_type_object_index(&held_value(value))
}

/// `value` out of its container.
// Cost: O(1).
fn held_value(value: &Value) -> Value {
    if matches!(value.view(), ValueView::HashEntryRef { .. }) {
        value.hash_entry_read()
    } else {
        value.deref_container()
    }
}

/// The type name rakudo's `Int` candidates take without numifying it.
// Cost: O(1).
fn is_int_type(name: &str) -> bool {
    matches!(name, "Int" | "Bool" | "UInt")
}

impl Interpreter {
    /// Refuses `index` when it is a type object, unless a user
    /// `postcircumfix:<[ ]>` could take it. `target` is the aggregate and
    /// `spelled` the variable it was read from, when the caller knows it.
    // Cost: O(1) for a defined index; `user_subscript_candidate_possible` and
    // the name otherwise.
    #[inline]
    pub(crate) fn refuse_undefined_index(
        &mut self,
        index: &Value,
        target: Option<&Value>,
        spelled: Option<&str>,
    ) -> Result<(), RuntimeError> {
        if !is_undefined(index) || self.user_positional_subscript_possible() {
            return Ok(());
        }
        Err(self.type_object_index_error(index, target, spelled))
    }

    /// Whether one of the `depth` subscripts on top of the stack is undefined
    /// or a list, which [`Self::check_chained_store_indices`] looks at.
    // Cost: O(d), d = depth.
    pub(super) fn chained_store_index_is_odd(&self, depth: usize) -> bool {
        self.stack
            .iter()
            .rev()
            .take(depth)
            .any(|index| matches!(index.view(), ValueView::Array(..)) || is_undefined(index))
    }

    /// The chained store into the variable `spelled` whose subscripts are the
    /// top of the stack (the innermost one last), `positional` telling which
    /// are `[ ]`, innermost first: a type object as one of those is refused,
    /// and a slice has its undefined indices numified.
    // Cost: O(d + n), d = subscripts, n = elements of the list ones.
    pub(super) fn check_chained_store_indices(
        &mut self,
        spelled: &str,
        positional: &[bool],
    ) -> Result<(), RuntimeError> {
        let top = self.stack.len();
        for (level, _) in positional.iter().enumerate().filter(|(_, p)| **p) {
            let Some(at) = top.checked_sub(level + 1) else {
                break;
            };
            if is_undefined(&self.stack[at]) {
                let index = self.stack[at].clone();
                self.refuse_undefined_index(&index, None, Some(spelled))?;
            } else if matches!(self.stack[at].view(), ValueView::Array(..))
                && !self.user_positional_subscript_possible()
            {
                let index = std::mem::replace(&mut self.stack[at], Value::NIL);
                self.stack[at] = self.undefined_indices_as_int(index)?;
            }
        }
        Ok(())
    }

    /// The error rakudo raises for `@a[$i]` when `$i` is a type object. A
    /// `target` that no container describes goes unnamed.
    // Cost: O(d), d = subscripts between the variable and the index.
    #[cold]
    pub(super) fn type_object_index_error(
        &self,
        index: &Value,
        target: Option<&Value>,
        spelled: Option<&str>,
    ) -> RuntimeError {
        let index = index.deref_container();
        let shown = match index.view() {
            ValueView::Package(name) => {
                format!("({})", crate::value::user_facing_type_name(&name.resolve()))
            }
            _ => "Nil".to_string(),
        };
        let name = match spelled {
            // A `$` variable bound to an aggregate shows the aggregate's name.
            Some(name) => self.variable_descriptor_name(name).or_else(|| {
                let held = self.current_scalar(name.trim_start_matches('$'));
                Self::aggregate_descriptor_name(&held)
            }),
            None => self.subscripted_variable_name(),
        };
        let name = name
            .or_else(|| Self::aggregate_descriptor_name(target?))
            .unwrap_or_default();
        RuntimeError::new(format!(
            "Unable to call postcircumfix {name}[ {shown} ] with a type object\n\
             Indexing requires a defined object"
        ))
    }

    /// The name of the variable the running subscript op reads its aggregate
    /// from, directly or through other subscripts.
    // Cost: O(d), d = subscripts between the variable and the index.
    fn subscripted_variable_name(&self) -> Option<String> {
        let (site_code, ip) = self.numeric_op_site;
        if site_code == 0 || site_code != self.current_code {
            return None;
        }
        // SAFETY: as in `numeric_operand_var_name`.
        let code = unsafe { &*(site_code as *const CompiledCode) };
        let key = operand_start(code, ip.checked_sub(1)?)?;
        let last = key.checked_sub(1)?;
        let first = operand_start(code, last)?;
        let name = variable_read_by(code, first)?;
        // A loop's topic has the name of the element it is.
        if name.starts_with("__mutsu_") {
            return None;
        }
        if first == last && !name.starts_with(['@', '%']) {
            // A value no container holds (a readonly parameter) has no name.
            let bound = || {
                let held = self.current_scalar(name.trim_start_matches('$'));
                Self::aggregate_descriptor_name(&held).filter(|name| name != "element")
            };
            return Some(
                self.variable_descriptor_name(&name)
                    .or_else(bound)
                    .unwrap_or_default(),
            );
        }
        if first != last && !name.starts_with(['@', '%']) {
            return None;
        }
        self.variable_descriptor_name(&name)
    }

    /// The name the descriptor of the variable spelled `name` has: of an `@` or
    /// `%` variable the aggregate's own, of a `$` one its container's. `None`
    /// for a value with no container behind it.
    // Cost: as `named_operand_container`.
    fn variable_descriptor_name(&self, name: &str) -> Option<String> {
        if name.starts_with(['@', '%']) {
            let held = self.current_scalar(name);
            return Self::aggregate_descriptor_name(&held);
        }
        if name.starts_with(['\\', '&']) {
            return None;
        }
        let spelled = if name.starts_with('$') {
            name.to_string()
        } else {
            format!("${name}")
        };
        self.named_operand_container(crate::symbol::Symbol::intern(&spelled))
    }

    /// The name the descriptor of the aggregate `target` has: `element` for an
    /// Array nothing was declared as, `None` for one with no descriptor.
    // Cost: O(1).
    fn aggregate_descriptor_name(target: &Value) -> Option<String> {
        let target = target.deref_container();
        match target.descalarize().view() {
            ValueView::Array(items, kind) if kind.is_real_array() && items.shape.is_some() => {
                Some("element".to_string())
            }
            ValueView::Array(items, kind) if kind.is_real_array() => {
                Some(items.descriptor_name.as_deref().unwrap_or("element").into())
            }
            ValueView::Hash(map) => map.descriptor_name.as_deref().map(str::to_string),
            _ => None,
        }
    }

    /// `index`, one of the indices of a slice, as the `Int` an undefined one
    /// numifies to: 0 with a warning that calls it `name`. A defined index
    /// passes unchanged.
    // Cost: O(1), plus the warning.
    fn undefined_index_as_int(
        &mut self,
        index: Value,
        name: Option<String>,
    ) -> Result<Value, RuntimeError> {
        if !is_undefined(&index) {
            return Ok(index);
        }
        let index = held_value(&index);
        let ValueView::Package(type_name) = index.view() else {
            return self.raise_resumable_warning("Use of Nil in numeric context", Value::int(0));
        };
        let type_name = type_name.resolve();
        if is_int_type(&type_name) {
            return Err(RuntimeError::new(format!(
                "Cannot use '{type_name}' as an index"
            )));
        }
        if matches!(
            type_name.as_str(),
            "Str" | "Num" | "Rat" | "FatRat" | "Complex"
        ) {
            return self.try_compiled_method_or_interpret(index, "Int", Vec::new());
        }
        self.warn_named_uninitialized_numeric(&type_name, name, Value::int(0))
    }

    /// The dimension `dim` of a multi-dim subscript, an undefined one as the
    /// `Int` it numifies to.
    // Cost: O(1), plus the warning.
    pub(super) fn undefined_dimension_as_int(&mut self, dim: Value) -> Result<Value, RuntimeError> {
        if !is_undefined(&dim) {
            return Ok(dim);
        }
        let name = crate::vm::vm_element_operand_name::list_element_name(&Value::NIL, &dim, 0);
        self.undefined_index_as_int(dim, name)
    }

    /// The slice `index` with every undefined index in it, also in a nested
    /// slice, as the `Int` it numifies to. Any other subscript passes
    /// unchanged.
    // Cost: O(n), n = elements of a list subscript.
    pub(super) fn undefined_indices_as_int(&mut self, index: Value) -> Result<Value, RuntimeError> {
        let holds_undefined = |items: &[Value]| {
            items
                .iter()
                .any(|item| is_undefined(item) || matches!(item.view(), ValueView::Array(..)))
        };
        let ints = match index.view() {
            ValueView::Array(items, kind)
                if !kind.is_itemized()
                    && items.lazy_tail.is_none()
                    && holds_undefined(items.items()) =>
            {
                let mut ints = Vec::with_capacity(items.len());
                for (at, item) in items.iter().enumerate() {
                    ints.push(if is_undefined(item) {
                        let name =
                            crate::vm::vm_element_operand_name::list_element_name(&index, item, at);
                        self.undefined_index_as_int(item.clone(), name)?
                    } else {
                        self.undefined_indices_as_int(item.clone())?
                    });
                }
                ints
            }
            _ => return Ok(index),
        };
        Ok(Value::array(ints))
    }
}

/// The op the operand that ends at `last` starts with: a single load, or a
/// variable followed by subscripts that are single loads themselves.
// Cost: O(d), d = subscripts of the operand.
fn operand_start(code: &CompiledCode, last: usize) -> Option<usize> {
    let mut at = last;
    loop {
        match code.ops.get(at)? {
            OpCode::Index { .. }
            | OpCode::IndexInvocantRef { .. }
            | OpCode::IndexAutovivifyLazy { .. } => {
                let key = at.checked_sub(1)?;
                if !matches!(code.ops[key], OpCode::LoadConst(_))
                    && variable_read_by(code, key).is_none()
                {
                    return None;
                }
                at = key.checked_sub(1)?;
            }
            OpCode::LoadConst(_) => return Some(at),
            _ => return variable_read_by(code, at).map(|_| at),
        }
    }
}

/// The name of the variable the op at `at` reads, as the frame spells it.
// Cost: O(1).
fn variable_read_by(code: &CompiledCode, at: usize) -> Option<String> {
    let named = |name_idx: u32| Some(code.const_sym(name_idx).resolve());
    match code.ops.get(at)? {
        OpCode::GetLocal(slot) | OpCode::GetLocalRaw(slot) | OpCode::GetLocalDeferred(slot) => {
            code.locals.get(*slot as usize).cloned()
        }
        OpCode::GetGlobal(name_idx, _)
        | OpCode::GetGlobalDeferred(name_idx, _)
        | OpCode::GetArrayVar(name_idx)
        | OpCode::GetHashVar(name_idx)
        | OpCode::GetOurVar(name_idx)
        | OpCode::GetUpvalue { name_idx, .. }
        | OpCode::GetUpvalueDeferred { name_idx, .. }
        | OpCode::GetLexFree { name_idx, .. }
        | OpCode::GetLexFreeDeferred { name_idx, .. } => named(*name_idx),
        _ => None,
    }
}
