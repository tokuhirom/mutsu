use super::*;
use crate::value::ValueMap;

impl Interpreter {
    /// `func_override`, when given, is the routine to call (an operator an
    /// enclosing block's `use` bound, `OpCode::LexImportMeta`) instead of
    /// resolving `name_idx`'s name.
    #[allow(clippy::too_many_arguments)]
    pub(super) fn exec_hyper_func_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        dwim_left: bool,
        dwim_right: bool,
        writeback: bool,
        func_override: Option<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let right = self.stack.pop().unwrap_or(Value::NIL);
        let left = self.stack.pop().unwrap_or(Value::NIL);
        let left_itemized = crate::vm::vm_hyper_ops::is_itemized_operand(&left);
        let right_itemized = crate::vm::vm_hyper_ops::is_itemized_operand(&right);
        // Hyper descends through Scalar containers (see deitemize_hyper_operand).
        let right = crate::vm::vm_hyper_ops::deitemize_hyper_operand(&right);
        let left = crate::vm::vm_hyper_ops::deitemize_hyper_operand(&left);
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx).to_string();
        // Resolve a concrete code-ref value when `name` refers to a lexical
        // `&name` variable (e.g. the `&op`/`&metaop` loop variables in
        // S03-metaops/infix.t). Such calls must go through the Interpreter closure
        // dispatch (`vm_call_on_value`) so sigilless `rw` binding and the
        // return value behave the same as a named-sub call; the interpreter
        // fallback mishandles both for mutating sigilless subs.
        // A `&op` the frame binds itself (a `&op` parameter) lives only in a
        // local slot, never in the env (#9464).
        let func_value: Option<Value> = if func_override.is_some() {
            func_override
        } else {
            let bare = name.trim_start_matches('&');
            let mut found = self.frame_amp_callable(code, bare).filter(|v| {
                matches!(
                    v.view(),
                    ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                )
            });
            for key in [format!("&{}", bare), bare.to_string()] {
                if found.is_some() {
                    break;
                }
                if let Some(v) = self.env().get(&key)
                    && matches!(
                        v.view(),
                        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. }
                    )
                {
                    found = Some(v.clone());
                    break;
                }
            }
            found
        };
        let op_name = match func_value.as_ref().map(Value::view) {
            Some(ValueView::Sub(data)) => data.name.resolve(),
            Some(ValueView::Routine { name, .. }) => name.resolve(),
            _ => name.clone(),
        };
        let op_name = op_name
            .strip_prefix("infix:<")
            .and_then(|op| op.strip_suffix('>'))
            .unwrap_or(op_name.trim_start_matches('&'));
        self.refuse_unordered_hyper(&left, &right, op_name, dwim_left, dwim_right)?;
        // QuantHash (Set/Bag/Mix) operands: reuse the plain-Hash hyper logic by
        // projecting each to a `key => weight` Hash, then convert the result
        // (and any write-back value) back to the donor operand's QuantHash
        // type (`hyper_quanthash_result`).
        let quant_result = crate::vm::vm_hyper_quanthash::hyper_quanthash_result(&left, &right);
        let (left, right) = (
            crate::vm::vm_hyper_quanthash::quanthash_to_hash(&left)?,
            crate::vm::vm_hyper_quanthash::quanthash_to_hash(&right)?,
        );
        // Hash operands: apply the code-ref to each value key-by-key, mirroring
        // the dwim key-set semantics of `exec_hyper_op`.
        if matches!(left.view(), ValueView::Hash(..)) || matches!(right.view(), ValueView::Hash(..))
        {
            let stack_before = self.stack.len();
            let mutated = self.exec_hyper_func_op_hash(
                left,
                right,
                &name,
                func_value.as_ref(),
                dwim_left,
                dwim_right,
                writeback,
                compiled_fns,
            )?;
            if let Some((kind, mutable)) = quant_result {
                let pushed: Vec<Value> = self.stack.split_off(stack_before);
                for v in pushed {
                    self.stack
                        .push(crate::vm::vm_hyper_quanthash::hash_to_quanthash(
                            v, kind, mutable,
                        ));
                }
            }
            return Ok(mutated);
        }
        let both_scalar =
            !crate::vm::vm_hyper_ops::is_listy(&left) && !crate::vm::vm_hyper_ops::is_listy(&right);
        let left_list = Interpreter::value_to_list(&left);
        let right_list = Interpreter::value_to_list(&right);
        let left_len = left_list.len();
        let right_len = right_list.len();
        // An empty side that dwims, or that meets one that does, leaves nothing
        // to apply the function to, as in `hyper_op_pair`.
        if (left_len == 0 || right_len == 0) && (left_len == right_len || dwim_left || dwim_right) {
            let result = self.hyper_list_result(&left, &right, Vec::new());
            self.stack.push(result);
            if writeback {
                self.stack.push(left);
            }
            return Ok(false);
        }
        let length_mismatch = || {
            RuntimeError::new(format!(
                "Non-dwimmy hyper operator: left has {} elements, right has {}",
                left_len, right_len
            ))
        };
        let result_len = if !dwim_left && !dwim_right {
            if left_len != right_len {
                return Err(length_mismatch());
            }
            left_len
        } else if dwim_left && dwim_right {
            std::cmp::max(left_len, right_len)
        } else if dwim_right {
            // Only the right side dwims: it is cycled up to the (fixed) left
            // length, so the right must not be longer than the left.
            if right_len > left_len {
                return Err(length_mismatch());
            }
            left_len
        } else {
            // Only the left side dwims: it is cycled up to the (fixed) right
            // length, so the left must not be longer than the right.
            if left_len > right_len {
                return Err(length_mismatch());
            }
            right_len
        };
        // When the left operand is a writable lvalue and the code-ref's first
        // parameter is bindable `rw` (sigilless `\a`, `$a is rw`, or `is raw`),
        // pass each left element by writable reference so a mutating code-ref
        // (e.g. `&[+=]`) writes back. We then collect the (possibly mutated)
        // left elements and leave them on the stack for the compiler-emitted
        // store into the lvalue.
        let func_writable = self.hyper_func_first_param_writable(
            &name,
            func_value.as_ref(),
            compiled_fns,
            &left_list,
            &right_list,
        );
        // An assignment meta-op (`&[+=]`) applied to a non-lvalue left operand
        // (a literal or literal list, e.g. `3 >>[&metaop]<< @a`) cannot write
        // back and dies, just like `3 += 1` would. (A sigilless user sub that
        // does not actually assign — e.g. `cst` — must NOT die here; it dies
        // naturally only if its body assigns to the read-only bound value.)
        if !writeback && is_assign_metaop_ref(func_value.as_ref()) {
            return Err(RuntimeError::new(
                "Cannot modify an immutable value".to_string(),
            ));
        }
        let do_writeback = writeback && func_writable;
        // Look up the function by name (&name variable or compiled function)
        let mut results = Vec::with_capacity(result_len);
        let mut mutated_left: Vec<Value> =
            Vec::with_capacity(if do_writeback { result_len } else { 0 });
        let mut changed = false;
        for i in 0..result_len {
            let l = if left_len == 0 {
                Value::int(0)
            } else {
                left_list[i % left_len].clone()
            };
            let zero = Value::int(0);
            let r = if right_len == 0 {
                &zero
            } else {
                &right_list[i % right_len]
            };
            if crate::vm::vm_hyper_ops::is_listy(&l) || crate::vm::vm_hyper_ops::is_listy(r) {
                // A nested structure is descended into: the routine gets its
                // leaves.
                self.stack.push(l.clone());
                self.stack.push(r.clone());
                changed |= self.exec_hyper_func_op(
                    code,
                    name_idx,
                    dwim_left,
                    dwim_right,
                    do_writeback,
                    func_value.clone(),
                    compiled_fns,
                )?;
                if do_writeback {
                    mutated_left.push(self.stack.pop().unwrap_or(Value::NIL));
                }
                results.push(self.stack.pop().unwrap_or(Value::NIL));
            } else if do_writeback {
                let synth = format!("__mutsu_hyperfn_lv_{}", i);
                self.env_mut().insert(synth.clone(), l.clone());
                let varref =
                    crate::runtime::types::make_varref_value(synth.clone(), l.clone(), None);
                let call_args = vec![varref, r.clone()];
                let result = self.dispatch_hyper_func_call(
                    &name,
                    func_value.as_ref(),
                    call_args,
                    compiled_fns,
                )?;
                results.push(result);
                let updated = self.env().get(&synth).cloned().unwrap_or_else(|| l.clone());
                self.env_mut().remove(&synth);
                changed |= !updated.deref_container().same_binding(&l.deref_container());
                mutated_left.push(updated);
            } else {
                let call_args = vec![l, r.clone()];
                let result = self.dispatch_hyper_func_call(
                    &name,
                    func_value.as_ref(),
                    call_args,
                    compiled_fns,
                )?;
                results.push(result);
            }
        }
        let wrap = |this: &mut Self, items: Vec<Value>| -> Value {
            if both_scalar && items.len() == 1 {
                items.into_iter().next().unwrap()
            } else {
                this.hyper_list_result(&left, &right, items)
            }
        };
        // For writeback, push the mutated-left value first (consumed by the
        // store op) and leave the function results on top as the expression
        // value.
        // The result inherits the itemization of the structure-donating operand
        // (matching exec_hyper_op).
        let itemize_result =
            left_itemized || (!crate::vm::vm_hyper_ops::is_listy(&left) && right_itemized);
        let finish = |v: Value| -> Value {
            if itemize_result {
                Self::itemize_value(v)
            } else {
                v
            }
        };
        if writeback {
            let result = wrap(self, results);
            let writeback_val = if do_writeback {
                wrap(self, mutated_left)
            } else {
                // Nothing was mutated: the emitted store is skipped.
                left.clone()
            };
            self.stack.push(finish(result));
            self.stack.push(writeback_val);
        } else {
            let result = wrap(self, results);
            self.stack.push(finish(result));
        }
        Ok(changed)
    }

    /// Hash variant of `exec_hyper_func_op`: apply a code-ref to hash values
    /// key-by-key. Supports hash-hash (matched by key, dwim selecting the key
    /// set) and hash-scalar broadcasting, plus `rw` write-back of the mutated
    /// left hash for `%a >>[&metaop]<< %b`.
    #[allow(clippy::too_many_arguments)]
    fn exec_hyper_func_op_hash(
        &mut self,
        left: Value,
        right: Value,
        name: &str,
        func_value: Option<&Value>,
        dwim_left: bool,
        dwim_right: bool,
        writeback: bool,
        compiled_fns: &CompiledFns,
    ) -> Result<bool, RuntimeError> {
        let probe_left: Vec<Value> = match left.view() {
            ValueView::Hash(m) => m.values().cloned().collect(),
            _ => vec![left.clone()],
        };
        let probe_right: Vec<Value> = match right.view() {
            ValueView::Hash(m) => m.values().cloned().collect(),
            _ => vec![right.clone()],
        };
        let func_writable = self.hyper_func_first_param_writable(
            name,
            func_value,
            compiled_fns,
            &probe_left,
            &probe_right,
        );
        // An assignment meta-op whose left operand is not a writable hash lvalue
        // (e.g. `3 <<[&metaop]>> %a`, where the scalar would be the mutated
        // element) cannot write back and therefore dies.
        if !(writeback && matches!(left.view(), ValueView::Hash(..)))
            && is_assign_metaop_ref(func_value)
        {
            return Err(RuntimeError::new(
                "Cannot modify an immutable value".to_string(),
            ));
        }
        let do_writeback = writeback && matches!(left.view(), ValueView::Hash(..)) && func_writable;
        // Determine the key set and a per-key (left, right) value source.
        let (keys, la, ra, right_scalar) = match (left.view(), right.view()) {
            (ValueView::Hash(la), ValueView::Hash(ra)) => {
                let keys: Vec<String> = match (dwim_left, dwim_right) {
                    (false, false) => {
                        let mut ks: Vec<String> = la.keys().cloned().collect();
                        for k in ra.keys() {
                            if !la.contains_key(k) {
                                ks.push(k.clone());
                            }
                        }
                        ks
                    }
                    (true, true) => la.keys().filter(|k| ra.contains_key(*k)).cloned().collect(),
                    (false, true) => la.keys().cloned().collect(),
                    (true, false) => ra.keys().cloned().collect(),
                };
                (keys, Some(la.clone()), Some(ra.clone()), None)
            }
            (ValueView::Hash(la), _) => {
                // `%hash OP scalar`: the scalar (right) must be on a dwim side
                // to broadcast over the hash's keys; otherwise the lengths
                // mismatch (N vs 1) and it is a non-dwimmy error.
                if !dwim_right {
                    return Err(RuntimeError::new(
                        "Non-dwimmy hyper operator: cannot apply a hash against a non-dwim scalar"
                            .to_string(),
                    ));
                }
                let keys: Vec<String> = la.keys().cloned().collect();
                (keys, Some(la.clone()), None, Some(right.clone()))
            }
            (_, ValueView::Hash(ra)) => {
                // `scalar OP %hash`: the scalar (left) must be on a dwim side.
                if !dwim_left {
                    return Err(RuntimeError::new(
                        "Non-dwimmy hyper operator: cannot apply a non-dwim scalar against a hash"
                            .to_string(),
                    ));
                }
                let keys: Vec<String> = ra.keys().cloned().collect();
                (keys, None, Some(ra.clone()), None)
            }
            _ => unreachable!("exec_hyper_func_op_hash called without a hash operand"),
        };
        let identity = Value::int(0);
        let mut result: ValueMap = crate::value::user_key_map::with_capacity(keys.len());
        let mut mutated: ValueMap =
            crate::value::user_key_map::with_capacity(if do_writeback { keys.len() } else { 0 });
        // Object-hash identity (`{Any}`-keyed, `.WHICH`-stored) is per-key
        // metadata carried in `original_keys`, not derivable from the
        // `.WHICH`-string key alone — merge it from whichever side(s)
        // actually have it for each key surviving into the result. Mirrors
        // the symbolic-operator hyper op fix in `hyper_op_pair`
        // (vm_hyper_ops.rs).
        let mut original_keys: ValueMap = ValueMap::default();
        let mut changed = false;
        for key in keys {
            let l = match &la {
                Some(m) => m.get(&key).cloned().unwrap_or_else(|| identity.clone()),
                None => left.clone(),
            };
            let r = match (&ra, &right_scalar) {
                (Some(m), _) => m.get(&key).cloned().unwrap_or_else(|| identity.clone()),
                (None, Some(s)) => s.clone(),
                (None, None) => identity.clone(),
            };
            if let Some(ok) = la
                .as_ref()
                .and_then(|m| m.original_keys.as_ref())
                .and_then(|m| m.get(&key))
                .or_else(|| {
                    ra.as_ref()
                        .and_then(|m| m.original_keys.as_ref())
                        .and_then(|m| m.get(&key))
                })
            {
                original_keys.insert(key.clone(), ok.clone());
            }
            if do_writeback {
                let synth = format!("__mutsu_hyperfn_lvh_{}", key);
                self.env_mut().insert(synth.clone(), l.clone());
                let varref =
                    crate::runtime::types::make_varref_value(synth.clone(), l.clone(), None);
                let call_args = vec![varref, r];
                let v = self.dispatch_hyper_func_call(name, func_value, call_args, compiled_fns)?;
                let updated = self.env().get(&synth).cloned().unwrap_or_else(|| l.clone());
                self.env_mut().remove(&synth);
                changed |= !updated.deref_container().same_binding(&l.deref_container());
                result.insert(key.clone(), v);
                mutated.insert(key, updated);
            } else {
                let call_args = vec![l, r];
                let v = self.dispatch_hyper_func_call(name, func_value, call_args, compiled_fns)?;
                result.insert(key, v);
            }
        }
        // Inherit object-hash / typed-value identity from whichever operand
        // carries it, left preferred to match the key-set precedence above.
        let key_type = la
            .as_ref()
            .and_then(|m| m.key_type.clone())
            .or_else(|| ra.as_ref().and_then(|m| m.key_type.clone()));
        let value_type = la
            .as_ref()
            .and_then(|m| m.value_type.clone())
            .or_else(|| ra.as_ref().and_then(|m| m.value_type.clone()));
        let declared_type = la
            .as_ref()
            .and_then(|m| m.declared_type.clone())
            .or_else(|| ra.as_ref().and_then(|m| m.declared_type.clone()));
        let tagged_hash = |map: ValueMap| {
            let mut data = crate::value::HashData::new(map);
            data.key_type = key_type.clone();
            data.value_type = value_type.clone();
            data.declared_type = declared_type.clone();
            if !original_keys.is_empty() {
                data.original_keys = Some(original_keys.clone());
            }
            Value::hash_with_data(Value::hash_arc(data))
        };
        let result_hash = tagged_hash(result);
        if writeback {
            let writeback_val = if do_writeback {
                tagged_hash(mutated)
            } else {
                left
            };
            self.stack.push(result_hash);
            self.stack.push(writeback_val);
        } else {
            self.stack.push(result_hash);
        }
        Ok(changed)
    }

    /// Dispatch a single per-element call of a hyper function-op. Lexical
    /// code-refs (`func_value`) go through the Interpreter closure dispatch; named subs
    /// go through the compiled-first path.
    fn dispatch_hyper_func_call(
        &mut self,
        name: &str,
        func_value: Option<&Value>,
        call_args: Vec<Value>,
        compiled_fns: &CompiledFns,
    ) -> Result<Value, RuntimeError> {
        if let Some(fv) = func_value {
            self.vm_call_on_value(fv.clone(), call_args, Some(compiled_fns))
        } else {
            self.call_function_compiled_first(name, call_args, compiled_fns)
        }
    }

    /// Determine whether the code-ref named `name` binds its first positional
    /// parameter in a way that can write back to the caller (sigilless raw,
    /// `is rw`, or `is raw`). Used to decide whether a hyper function-op should
    /// pass left elements by writable reference.
    fn hyper_func_first_param_writable(
        &mut self,
        name: &str,
        func_value: Option<&Value>,
        compiled_fns: &CompiledFns,
        left_list: &[Value],
        right_list: &[Value],
    ) -> bool {
        let probe = vec![
            left_list.first().cloned().unwrap_or(Value::int(0)),
            right_list.first().cloned().unwrap_or(Value::int(0)),
        ];
        fn writable(pd: &crate::ast::ParamDef) -> bool {
            pd.sigilless || pd.traits.iter().any(|t| t == "rw" || t == "raw")
        }
        // A code-ref held in a lexical `&name` variable: inspect its SubData.
        // An assignment meta-operator routine (`&[+=]`, `&[~=]`, ...) mutates
        // its first argument even though its synthesized signature does not
        // carry an `rw` marker. Detect it by name so the element is passed by
        // writable reference.
        if let Some(ValueView::Routine { name: rname, .. }) = func_value.map(Value::view)
            && let Some(inner) = rname
                .resolve()
                .strip_prefix("infix:<")
                .and_then(|s| s.strip_suffix('>'))
            && inner.ends_with('=')
            && inner.len() > 1
            && !matches!(
                inner,
                "==" | "!=" | "<=" | ">=" | "===" | "!==" | "=:=" | "!=:=" | "<=>"
            )
        {
            return true;
        }
        let sub = match func_value.map(Value::view) {
            Some(ValueView::Sub(data)) => Some(data.clone()),
            Some(ValueView::WeakSub(weak)) => weak.upgrade(),
            _ => None,
        };
        if let Some(data) = sub {
            return data.param_defs.first().map(writable).unwrap_or(false);
        }
        if let Some(cf) =
            self.find_compiled_function(compiled_fns, name, Symbol::intern(name), &probe)
        {
            return cf.param_defs.first().map(writable).unwrap_or(false);
        }
        if let Some(def) = loan_env!(self, resolve_function_with_types(name, &probe))
            .ok()
            .flatten()
        {
            return def.param_defs.first().map(writable).unwrap_or(false);
        }
        false
    }
}

/// True when the resolved code-ref is a built-in assignment meta-operator
/// (`&[+=]`, `&[~=]`, ...) — a `Routine` named `infix:<op=>`. Such a
/// routine unconditionally mutates its first argument, so applying it to a
/// non-lvalue is a hard error.
fn is_assign_metaop_ref(func_value: Option<&Value>) -> bool {
    let Some(ValueView::Routine { name, .. }) = func_value.map(Value::view) else {
        return false;
    };
    let Some(inner) = name
        .resolve()
        .strip_prefix("infix:<")
        .and_then(|s| s.strip_suffix('>'))
        .map(str::to_string)
    else {
        return false;
    };
    inner.ends_with('=')
        && inner.len() > 1
        && !matches!(
            inner.as_str(),
            "==" | "!=" | "<=" | ">=" | "===" | "!==" | "=:=" | "!=:=" | "<=>"
        )
}
