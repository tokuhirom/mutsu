//! The "Use of uninitialized value $x of type Any in numeric context" warning
//! for a type-object operand of a numeric infix op (`$q + 1`, `$q == 0`), #9359.
use super::*;

impl Interpreter {
    /// Note that the numeric infix op at `ip` of `code` is about to run, and
    /// return the site it replaces, which the caller restores afterwards (see
    /// `Interpreter::numeric_op_site`).
    // Cost: O(1).
    #[inline]
    pub(crate) fn enter_numeric_op_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
    ) -> (usize, usize) {
        // ADR-22739 D2: the operand kinds of a numeric op in a recording chunk.
        #[cfg(feature = "jit")]
        if code.jit.spec.recording() {
            self.spec_record_operands(code, ip);
        }
        std::mem::replace(
            &mut self.numeric_op_site,
            (code as *const CompiledCode as usize, ip),
        )
    }

    /// Make the line of the numeric op being executed the current one: the op
    /// itself does not, and a warning names it.
    // Cost: O(log n), n = line entries of the chunk.
    fn sync_numeric_op_line(&mut self) {
        let (site_code, ip) = self.numeric_op_site;
        if site_code != 0 && site_code == self.current_code {
            // SAFETY: as in `numeric_operand_var_name`.
            let code = unsafe { &*(site_code as *const CompiledCode) };
            self.sync_source_line(code, ip);
        }
    }

    /// Warn about an undefined operand of a numeric infix op and resume with
    /// its numeric zero, as rakudo's generic `Any`-candidate coercion does. A
    /// defined operand and `Mu` (no numeric coercion at all) are handed back
    /// untouched; `check_numeric_operand_pair` has refused the others that do
    /// not count as 0. `side` is 0 for the left
    /// operand and 1 for the right one.
    // Cost: O(1) for a defined operand; the warning itself is O(h), h = active
    // CONTROL handlers.
    pub(crate) fn warn_uninitialized_numeric_operand(
        &mut self,
        value: Value,
        side: usize,
    ) -> Result<Value, RuntimeError> {
        if value.is_nil() {
            self.sync_numeric_op_line();
            return self.raise_resumable_warning("Use of Nil in numeric context", Value::int(0));
        }
        if !value.is_package_value() {
            return Ok(value);
        }
        self.sync_numeric_op_line();
        let var = self.numeric_operand_var_name(side);
        self.warn_uninitialized_numeric(value, var)
    }

    /// [`Self::warn_uninitialized_numeric_operand`] for an operand whose name,
    /// if it has one, the caller already knows.
    // Cost: as `warn_uninitialized_numeric_operand`.
    pub(crate) fn warn_uninitialized_numeric(
        &mut self,
        value: Value,
        var: Option<String>,
    ) -> Result<Value, RuntimeError> {
        let ValueView::Package(name) = value.view() else {
            return Ok(value);
        };
        let type_name = name.resolve();
        if type_name == "Mu" {
            return Ok(value);
        }
        // A class with a user `Numeric` method numifies even as a bare type
        // object (`class C { method Numeric { 3 } }; C + 2` is 5), exactly as
        // prefix `+` does.
        if self.has_user_method(&type_name, "Numeric") {
            let caller_code = self.current_code;
            let result = self.try_compiled_method_or_interpret(value.clone(), "Numeric", vec![]);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            return match result {
                Ok(numeric) => Ok(numeric),
                Err(_) => Ok(value),
            };
        }
        if let Some(refusal) = crate::runtime::undefined_numeric::uncounted_type_refusal(&type_name)
        {
            return Err(refusal);
        }
        let zero = Self::type_object_numeric_zero(&type_name);
        self.warn_named_uninitialized_numeric(&type_name, var, zero)
    }

    /// The warning itself, resumed with `zero`.
    // Cost: O(h), h = active CONTROL handlers.
    pub(crate) fn warn_named_uninitialized_numeric(
        &mut self,
        type_name: &str,
        var: Option<String>,
        zero: Value,
    ) -> Result<Value, RuntimeError> {
        let msg = format!(
            "Use of uninitialized value{} of type {} in numeric context",
            var.map(|v| format!(" {v}")).unwrap_or_default(),
            crate::value::user_facing_type_name(type_name),
        );
        let caller_code = self.current_code;
        let resumed = self.raise_resumable_warning(&msg, zero)?;
        self.reconcile_caller_after_internal_dispatch(caller_code);
        Ok(resumed)
    }

    /// The source names of both operands of the numeric op being executed.
    // Cost: O(log n), n = named ops in the chunk.
    pub(super) fn numeric_operand_var_names(&self) -> [Option<String>; 2] {
        [
            self.numeric_operand_var_name(0),
            self.numeric_operand_var_name(1),
        ]
    }

    /// The source name of operand `side` of the numeric op the interpreter
    /// loop is executing (see `CompiledCode::numeric_operand_names`), unless
    /// that name is bound straight to a value with no container behind it (a
    /// readonly parameter), which rakudo does not name either.
    ///
    /// TODO: a JIT-compiled op reaches here with no op index, so its warning
    /// goes unnamed; the shim would have to pass the op index it was compiled
    /// from.
    pub(super) fn numeric_operand_var_name(&self, side: usize) -> Option<String> {
        let (code, ip) = self.operand_site_code()?;
        self.named_operand_container(code.numeric_operand_names_at(ip)[side]?)
    }

    // Cost: O(log n), n = named parts sites.
    pub(super) fn slice_operand_name(&self, side: usize, index: usize) -> Option<String> {
        let (code, ip) = self.operand_site_code()?;
        if !matches!(code.ops.get(ip), Some(OpCode::HyperOp { .. })) {
            return None;
        }
        let path = code.interp_part_names_at(ip).get(index * 2 + side)?;
        self.named_operand_container((*path)?)
    }

    fn operand_site_code(&self) -> Option<(&CompiledCode, usize)> {
        let (site_code, ip) = self.numeric_op_site;
        if site_code == 0 || site_code != self.current_code {
            return None;
        }
        // SAFETY: `current_code` addresses the CompiledCode of the frame whose
        // op is running right now (an ancestor stack frame, see its doc).
        let code = unsafe { &*(site_code as *const CompiledCode) };
        Some((code, ip))
    }

    /// Run the coercion `body` of the op at `ip` (`$x.Str`, `+$x`) with the op
    /// noted as the site a "Use of uninitialized value" warning names, when its
    /// operand is a type object the compiler could name. Every other operand
    /// runs `body` directly.
    // Cost: O(1) over `body` for a chunk that names no operand or an operand
    // that is not a type object; O(log n) otherwise, n = named ops in the chunk.
    #[inline]
    pub(super) fn with_named_operand_site<T>(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        body: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if code.interp_part_names.is_empty() || !self.names_type_object_operand(code, ip) {
            return body(self);
        }
        self.at_operand_site(code, ip, body)
    }

    /// Run the string comparison `body` of the op at `ip` with the op noted as
    /// the site a warning names, when one of its two operands is a type object.
    // Cost: O(1) over `body`.
    #[inline]
    pub(super) fn with_named_operands_site<T>(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        body: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if code.numeric_operand_names.is_empty()
            || !self.stack.iter().rev().take(2).any(|operand| {
                operand.is_package_value()
                    || operand.is_container_ref() && operand.deref_container().is_package_value()
            })
        {
            return body(self);
        }
        self.at_operand_site(code, ip, body)
    }

    /// Whether an operand of the hyper operator at `ip` is a type object with
    /// a name to warn about: `@a »+» $p`.
    // Cost: O(1) for a chunk that names no operand; O(log n) otherwise, n =
    // named ops in the chunk.
    #[inline]
    pub(super) fn hyper_names_operand(&self, code: &CompiledCode, ip: usize) -> bool {
        !code.interp_part_names_at(ip).is_empty()
            || !code.numeric_operand_names.is_empty()
                && self
                    .stack
                    .iter()
                    .rev()
                    .zip(code.numeric_operand_names_at(ip).iter().rev())
                    .any(|(operand, name)| name.is_some() && operand.with_deref(is_type_object))
    }

    /// Run the element op `body` at `ip`, whose key is the operand `below` the
    /// top of the stack. A type object as the key warns when the hash reads it
    /// as a `Str`: the op is noted as the site that warning names, at its own
    /// line.
    // Cost: O(1) over `body`.
    #[inline]
    pub(super) fn with_key_site<T>(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        below: usize,
        body: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if !self.stack.iter().rev().nth(below).is_some_and(|key| {
            key.is_package_value()
                || key.is_container_ref() && key.deref_container().is_package_value()
        }) {
            return body(self);
        }
        self.sync_source_line(code, ip);
        self.reuse_asked_key(code, ip);
        self.at_operand_site(code, ip, body)
    }

    /// The value of a closure's last statement `%h{$key} = v` is the element,
    /// read again with the key the store has asked for its `.Str`
    /// (`hold_stash_key`): that read warns no more.
    // Cost: O(1), plus the MRO walk for a class's own `Str`.
    #[cold]
    fn reuse_asked_key(&mut self, code: &CompiledCode, ip: usize) {
        let reads_again = matches!(
            code.ops[ip],
            OpCode::IndexTailElem { .. } | OpCode::IndexInvocantRef { vivify: false, .. }
        ) && matches!(
            ip.checked_sub(1).map(|before| &code.ops[before]),
            Some(OpCode::GetLocal(slot)) if code.locals.get(*slot as usize).is_some_and(|name| {
                name.starts_with(crate::opcode::STASH_KEY_SLOT)
            })
        );
        if reads_again {
            self.undefined_key_on_top_as_text();
        }
    }

    /// Run `body` with the op at `ip` noted as the site a warning names.
    // Cost: O(1) over `body`.
    pub(super) fn at_operand_site<T>(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        body: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let saved = std::mem::replace(
            &mut self.numeric_op_site,
            (code as *const CompiledCode as usize, ip),
        );
        let result = body(self);
        self.numeric_op_site = saved;
        result
    }

    /// Whether the op at `ip` has a named operand and it is a type object: the
    /// top of the stack, or the value below it for a dynamic method call, whose
    /// name is on top.
    fn names_type_object_operand(&self, code: &CompiledCode, ip: usize) -> bool {
        let below = usize::from(matches!(
            code.ops[ip],
            OpCode::CallMethodDynamic { .. } | OpCode::CallMethodDynamicMut { .. }
        ));
        let Some(operand) = self.stack.iter().rev().nth(below) else {
            return false;
        };
        // A variable argument of a call carries its name beside the value.
        let operand = operand.as_varref().map_or(operand, |(_, value, _)| value);
        let is_type_object = if operand.is_container_ref() {
            is_type_object(&operand.deref_container())
        } else if operand.is_hash_entry_ref_value() {
            // A tag probe: viewing the operand would force a lazy Match (#24443).
            // The topic of `given @a[9]`: an element that does not exist yet.
            is_type_object(&operand.hash_entry_read())
        } else {
            is_type_object(operand)
        };
        is_type_object && !code.interp_part_names_at(ip).is_empty()
    }

    /// The "Use of uninitialized value" message for the type object
    /// `type_name` in numeric context, naming the noted operand. The numeric
    /// types' own coercions numify the value rather than its container, so
    /// rakudo leaves those unnamed.
    // Cost: O(m) over `noted_operand_name`, m = the type's MRO length.
    pub(crate) fn numeric_uninit_message(&self, type_name: &str) -> String {
        const OWN_COERCION: [&str; 5] = ["Int", "Num", "Rat", "FatRat", "Complex"];
        let own = OWN_COERCION.contains(&type_name)
            || self
                .types
                .registry()
                .class_mro_readonly(type_name)
                .is_some_and(|mro| mro.iter().any(|c| OWN_COERCION.contains(&c.as_str())));
        let name = if own { None } else { self.noted_operand_name() };
        format!(
            "Use of uninitialized value{} of type {} in numeric context",
            name.map(|name| format!(" {name}")).unwrap_or_default(),
            crate::value::user_facing_type_name(type_name),
        )
    }

    /// The name of the operand of the noted coercion op (see
    /// [`Self::with_named_operand_site`]) when that op is what is running now.
    // Cost: O(1) when no op is noted; otherwise `named_operand_container`.
    pub(crate) fn noted_operand_name(&self) -> Option<String> {
        let (site_code, ip) = self.numeric_op_site;
        if site_code == 0 || site_code != self.current_code {
            return None;
        }
        // SAFETY: as in `numeric_operand_var_name`.
        let code = unsafe { &*(site_code as *const CompiledCode) };
        if matches!(code.ops.get(ip), Some(OpCode::HyperMethodCall { .. }))
            && let Some(names) = &self.io.element_operand_names
        {
            return names[0].clone();
        }
        let name = code.interp_part_names_at(ip).first().copied().flatten()?;
        self.named_operand_container(name)
    }

    /// The name rakudo's container descriptor gives the operand the source
    /// spells `name` (`$x`, `%h{'k'}`, `@a[3]`): the variable its container was
    /// declared as, which an alias shares; the element of an encoded path (see
    /// [`Self::element_operand_name`]); `None` for a name with no container behind it (a readonly
    /// parameter, `my $x := Int`).
    // Cost: O(d + a), d = depth of nested binding cells, a = alias chain length.
    pub(crate) fn named_operand_container(&self, name: crate::symbol::Symbol) -> Option<String> {
        let spelled = name.as_str();
        if let Some(bare) = spelled.strip_prefix('$') {
            if spelled.starts_with("$.")
                || self.lexicals.readonly_kind(bare).is_some()
                || self.is_readonly_loop_param(bare)
            {
                return None;
            }
            if bare == "_" {
                if let Some(source) = self.topic_source_name() {
                    return Some(source);
                }
                if self.topic_state.given_topic_depth > 0 && !self.topic_state.given_topic_rebound {
                    return None;
                }
            }
            if crate::ast::outer_topic::names_topic(bare) {
                return Some("$_".to_string());
            }
            let held = self.current_scalar(bare);
            return Some(
                self.scalar_container_name(bare, &held)
                    .unwrap_or_else(|| spelled.to_string()),
            );
        }
        if spelled.starts_with('&') {
            return Some(spelled.to_string());
        }
        if let Some(key) = spelled.strip_prefix('\\') {
            if key == "_"
                && let Some(source) = self.topic_source_name()
            {
                return Some(source);
            }
            return self.scalar_container_name(key, &self.current_scalar(key));
        }
        if let Some(slot) = mutsu_core::operand_path::decode_topic(spelled) {
            return self.topic_source_name().or_else(|| {
                let topic = self.locals.get(slot)?;
                self.scalar_container_name("_", topic)
            });
        }
        self.element_operand_name(spelled)
    }

    /// The container the current topic is an element of (`@a.map(...)`,
    /// `given @a[0]`) or the variable it aliases (`given $u`, `for $u`).
    fn topic_source_name(&self) -> Option<String> {
        if let Some(owner) = &self.topic_state.topic_owner {
            return Some(owner.to_string());
        }
        let source = self.topic_state.topic_source_var.as_deref()?;
        if source.starts_with("__") {
            return None;
        }
        Some(if source.starts_with(['$', '@', '%', '&']) {
            source.to_string()
        } else {
            format!("${source}")
        })
    }

    /// Whether `name` is the running frame's readonly `for` parameter
    /// (`for @a -> $e`), which holds a value and no container.
    fn is_readonly_loop_param(&self, name: &str) -> bool {
        if self.current_code == 0 {
            return false;
        }
        // SAFETY: as in `numeric_operand_var_name`.
        let code = unsafe { &*(self.current_code as *const CompiledCode) };
        self.find_local_slot(code, name)
            .and_then(|slot| code.binding_descs.get(slot))
            .is_some_and(|desc| desc.flags.readonly_loop_param())
    }

    /// The value the running frame's variable `name` holds, its container kept.
    pub(super) fn current_scalar(&self, name: &str) -> Value {
        if self.current_code != 0 {
            // SAFETY: as in `numeric_operand_var_name`.
            let code = unsafe { &*(self.current_code as *const CompiledCode) };
            if let Some(value) = self
                .find_local_slot(code, name)
                .and_then(|slot| self.locals.get(slot))
            {
                return value.clone();
            }
            // Match GetUpvalue when a closure holds the aggregate in a
            // captured cell that is no longer present in the environment.
            if !self.lexicals.escaping_our_lexical_names.is_empty()
                && let Some(value) = self.escaping_our_read(name)
            {
                return value;
            }
            if let Some(index) = code
                .upvalue_syms
                .iter()
                .position(|sym| sym.as_str() == name)
                && let Some(Some(value)) = self.upvalues.get(index)
            {
                return value.clone();
            }
        }
        self.env().get(name).cloned().unwrap_or(Value::NIL)
    }
}

/// A bare or role-mixed type object.
fn is_type_object(value: &Value) -> bool {
    value.is_package_value() || value.is_mixin_value()
}
