//! `GetGlobal` / `GetGlobalDeferred`: a scalar read by name.
//!
//! The opcode's whole arm, moved out of `exec_ops_group_00` so the slot form of a
//! routine-nested sub's free-variable read (`GetLexFree`, `vm_lexsub_free_slot.rs`)
//! runs exactly this resolution when its slot holds no binding yet.

use super::*;
use crate::meta_ns::MetaNs;

impl Interpreter {
    /// Push the value of the variable the constant `name_idx` names, resolved by name.
    // Cost: O(d) on a hit, d = env tiers walked (overlay -> parent chain -> base);
    // a miss runs the fallback chain, O(d + p*|name|), p = enclosing packages probed.
    pub(super) fn exec_get_global_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        ip: &mut usize,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // `GetGlobalDeferred` hands a pending `HashEntryRef` bind token
        // over whole; every other value reads exactly like `GetGlobal`.
        let is_topic = code.const_sym(name_idx) == crate::symbol::wk::topic();
        if is_topic && let Some(item) = self.tail_topic_item(code, *ip) {
            self.stack.push(item);
            *ip += 4;
            return Ok(());
        }
        if !self.control.left_catches.is_empty() && name == "!" {
            self.settle_resumed_error();
        }
        if matches!(code.ops[*ip], OpCode::GetGlobalDeferred(..))
            && let Some(held) = if is_topic && self.topic_lives_in_env(code) {
                self.env().get_sym(crate::symbol::wk::topic()).cloned()
            } else {
                self.get_env_with_main_alias(name)
            }
        {
            // The caller's binding may be a shared cell that holds the token.
            let token = match held.view() {
                ValueView::ContainerRef(cell) => cell.load(),
                _ => held,
            };
            if matches!(token.view(), ValueView::HashEntryRef { .. }) {
                self.stack.push(token);
                *ip += 1;
                return Ok(());
            }
        }
        // The topic: every routine's own `$_`, read in every `with` / `given`
        // body and statement-modifier loop. Answered from `env` exactly as the
        // scalar shortcut below answers it, without the probes ahead of that
        // shortcut that cannot hold `_` (see `topic_read_shortcut`).
        if is_topic
            && let Some(val) = self
                .topic_read_shortcut(code)
                .or_else(|| self.topic_cell_read(code))
        {
            self.stack.push(val);
            *ip += 1;
            return Ok(());
        }
        // `$0` is `$/[0]`, also when a called closure matched last.
        if name.starts_with(|c: char| c.is_ascii_digit())
            && let Some(shared) = self.shared_match_var()
            && let Ok(index) = name.parse()
        {
            self.stack
                .push(crate::vm::vm_value_helpers::bound_slash_positional(
                    &shared, index,
                ));
            *ip += 1;
            return Ok(());
        }
        // mutsu#17971: a routine-nested sub's free variable this call
        // already resolved to its alias cell (`vm_lexsub_free_cache.rs`).
        if let Some(val) = self.lexsub_free_cache_read(name, code.const_sym(name_idx)) {
            self.stack.push(val);
            *ip += 1;
            return Ok(());
        }
        if name == "?CALLER::LINE" {
            let line = self.get_caller_line(1).unwrap_or(Value::NIL);
            self.stack.push(line);
            *ip += 1;
            return Ok(());
        }
        // $*THREAD: the current thread's own Thread object.
        if name == "*THREAD" || name == "$*THREAD" {
            self.stack.push(crate::runtime::current_thread_value());
            *ip += 1;
            return Ok(());
        }
        // Atomic-variable read: only possible once some `atomicint`/atomic
        // storage has been registered under this name. Skip the whole check
        // (a `format!` plus two `var_type_constraint` lookups) on the hot
        // read path otherwise, which is the overwhelmingly common case.
        // The interpreter's own flag stays the first half: a thread cloned
        // before the atomic was registered reads its own variable directly.
        if self.lexicals.atomic_var_seen()
            && crate::runtime::atomic_names::atomic_name_possible(name)
        {
            if let Some(held) = self.atomic_outer_int(code, code.const_sym(name_idx)) {
                self.stack.push(held);
                *ip += 1;
                return Ok(());
            }
            let atomic_name = name.strip_prefix('$').unwrap_or(name);
            let atomic_name_key = MetaNs::AtomicName.owned_key_for_str(atomic_name);
            let is_atomic_int = loan_env!(self, var_type_constraint(name)).as_deref()
                == Some("atomicint")
                || loan_env!(self, var_type_constraint(atomic_name)).as_deref()
                    == Some("atomicint")
                || self.threads.get_shared_var(&atomic_name_key).is_some();
            if is_atomic_int {
                let fetched = self.vm_call_function(
                    "__mutsu_atomic_fetch_var",
                    vec![Value::str(atomic_name.to_string())],
                )?;
                self.stack.push(fetched);
                *ip += 1;
                return Ok(());
            }
        }
        // A twigiled attribute reads `self`'s shared cell.
        if let Some(cell_val) = self.read_self_attr_cell(name) {
            self.stack.push(cell_val);
            *ip += 1;
            return Ok(());
        }
        // Rakudo parity: a private-attribute read on a concrete invocant
        // whose class does not carry the attribute throws (P6opaque
        // no-such-attribute) instead of yielding Nil.
        if name.starts_with('!')
            && name.len() > 1
            && !name.starts_with("__")
            && let Some(err) = self.missing_private_attr_read_error(name)
        {
            return Err(err);
        }
        // Fast scalar read (J4 helper hot path): the dominant GetGlobal
        // shape is a plain env hit (topic `$_` reads in loop bodies,
        // dynamic vars). Serve it through the memoized per-slot Symbol —
        // no per-read intern, and no kebab-alias re-probe for the 1-char
        // topic name `_` (whose underscore otherwise sends every read
        // through the `_`->`-` pre-pass of get_env_with_main_alias).
        // Gate order reproduces the slow chain's precedence: the stores
        // consulted before env must be provably inactive (escaping-our
        // captures empty, no real current package, no ADR-0024 mainline
        // capture active), @/% names keep the slow path's atomic/
        // thread-clone arms, and Nil / LazyThunk / ContainerRef hits
        // fall through for the slow tail's default/type-object, force
        // and deref handling.
        //
        // ADR-0024: `mainline_lexical_frame_active()` must also gate
        // this shortcut, for a reason `is_container_ref()` alone does
        // NOT cover: a mainline named sub's captured cell is installed
        // into BOTH its own local slot and the env key at
        // registration, but an ordinary later `my $name = ...` in an
        // unrelated (shadow-slot) scope — even one the sub was NOT
        // declared inside — explicitly clears a stale `ContainerRef`
        // sitting in env under its own name before writing its fresh
        // value (`exec_set_local_op_inner`'s redeclaration guard), so
        // by the time the sub runs the env key can hold a perfectly
        // plain (non-cell) value that is NOT the sub's own captured
        // binding. `unit_lexical_slot`/`get_env_with_main_alias`
        // consult `unit_lexicals[MAINLINE_UNIT_KEY]` before env
        // precisely to survive that; this shortcut must not bypass it.
        // A pointy `for` parameter of the running call is the
        // innermost binding of its name, held in `env` while its loop
        // runs: it shadows a same-named file-scope or package-block
        // lexical and an `our` mirror, every store the slow chain
        // below asks before `env` (#17429 found `$x` in a module
        // routine's `for 1, 2 -> $x { ... }` reading the module's
        // `my $x` instead).
        let loop_bound = {
            let b0 = name.as_bytes().first().copied();
            !matches!(b0, Some(b'@' | b'%' | b'*'))
                && (name == "_" || !name.contains('_'))
                && !crate::qualified::is_qualified(code.const_sym(name_idx))
                && self.lexicals.escaping_our_lexical_names.is_empty()
                && self.topic_state.name_bound_by_loop_param(name)
        };
        let loop_param_val = if loop_bound {
            self.env().get_sym(code.const_sym(name_idx)).cloned()
        } else {
            None
        };
        let fast_hit = if let Some(val) = &loop_param_val {
            (!val.is_nil() && !val.is_container_ref() && !val.is_lazy_thunk_value())
                .then(|| val.clone())
        } else {
            let b0 = name.as_bytes().first().copied();
            if !matches!(b0, Some(b'@' | b'%'))
                // A dynamic or a `PROCESS::` name may resolve to the
                // process stash instead (ADR-11318); the slow chain
                // asks it first.
                && !(self.lexicals.process_dynamics_published()
                    && (b0 == Some(b'*') || name.starts_with("PROCESS::")))
                && (name == "_" || !name.contains('_'))
                // A package-qualified name reads `our_vars` first.
                && !crate::qualified::is_qualified(code.const_sym(name_idx))
                && self.lexicals.escaping_our_lexical_names.is_empty()
                // The topic is every routine's own (`env::routine_owned`):
                // never a mainline capture, a routine-nested sub's alias,
                // a package-block or file-scope lexical, so the four stores
                // these gates protect cannot hold it, and a module routine's
                // `$_` reads take this path too (#18274).
                && (name == "_" || self.env_only_free_read_possible(name))
            {
                debug_assert!(
                    name != "_" || self.topic_outside_env_stores_miss(code),
                    "a store ahead of env holds the topic"
                );
                match self.env().get_sym(code.const_sym(name_idx)) {
                    Some(val)
                        if !val.is_nil()
                            && !val.is_container_ref()
                            && !val.is_lazy_thunk_value() =>
                    {
                        Some(val.clone())
                    }
                    _ => None,
                }
            } else {
                None
            }
        };
        if let Some(val) = fast_hit {
            self.stack.push(val);
            *ip += 1;
            return Ok(());
        }
        let val = self.get_global_chain_value(code, name_idx, name, loop_param_val)?;
        // `OUR::`-qualified variable reads are scoped to the CURRENT
        // package (`$OUR::x` inside `package A {}` is `A::x`, bare `x`
        // at file scope). Authoritative: a miss is an undefined package
        // variable, so it overrides any same-named GLOBAL `our` the
        // generic chain above may have leaked (`our_pseudo_var_read`
        // returns None for non-`OUR::` names, leaving `val` untouched).
        let val = match self.our_pseudo_var_read(name) {
            Some(found) if found.is_nil() && !name.starts_with(['@', '%']) => {
                Value::package(crate::sym!("Any"))
            }
            Some(found) => found,
            None => val,
        };
        // When the value is Nil and the variable has a type constraint,
        // return the type object (consistent with GetLocal behavior).
        // No constraint probe here (ADR-0042 slice 3): a typed scalar's
        // type-object seed comes from its declaration and its Nil-reset
        // from the store path, so a Nil that reaches here — a `= Nil`
        // parameter default — is genuinely Nil. See the matching
        // comment in `vm_var_assign_local_get.rs`.
        // `$N` after a `:g` match or substitution, whose `$/` is a List of
        // Matches with no numbered entry of its own: `$/[N]` (#19861).
        let val = if val.is_nil()
            && let Some(found) = self.numbered_var_from_match_list(code, name)
        {
            found
        } else {
            val
        };
        let val = if val.is_nil() {
            match self.var_default(name) {
                Some(def) => def.clone(),
                None => val,
            }
        } else {
            val
        };
        // Force lazy thunks transparently on access. Tag-probed first: a
        // `view()` would materialize a lazy Match (see `exec_get_local_op`).
        let val = if val.is_lazy_thunk_value()
            && let ValueView::LazyThunk(thunk_data) = val.view()
        {
            self.force_lazy_thunk(&thunk_data)?
        } else {
            val
        };
        // Auto-deref ContainerRef for stack use (ContainerRef axis of the
        // decont family; moves through for the common non-container case).
        let val = val.into_deref();
        let val = if code.ops[*ip].reads_package_variable()
            && self.is_qualified_name_of_term(code.const_sym(name_idx), &val)
        {
            Value::package(crate::symbol::wk::any())
        } else {
            val
        };
        if matches!(code.ops[*ip], OpCode::GetGlobal(..)) {
            self.lexsub_free_cache_fill(code, name, code.const_sym(name_idx), &val);
        }
        self.stack.push(val);
        *ip += 1;
        Ok(())
    }

    /// Whether `value`, found under the store name `name` (`P::x`), is that of
    /// the term or type `P::x`, not of the variable `$P::x`: an enum value or a
    /// type object, where no `$` variable was ever stored.
    // Cost: O(1).
    fn is_qualified_name_of_term(&self, name: crate::symbol::Symbol, value: &Value) -> bool {
        let named = match value.view() {
            ValueView::Enum { key, .. } => key,
            ValueView::Package(ty) => crate::qualified::unqualified_part(ty),
            _ => return false,
        };
        crate::qualified::is_qualified(name)
            && crate::qualified::unqualified_part(name) == named
            && !self.lexicals.our_table().is_scalar_key(name)
    }

    /// Whether no store consulted ahead of `env` can hold the topic `_`, so
    /// that its env entry is its binding.
    // Cost: O(1).
    #[inline]
    pub(super) fn topic_lives_in_env(&self, code: &CompiledCode) -> bool {
        if (self.lexicals.atomic_var_seen()
            && crate::runtime::atomic_names::atomic_name_possible("_"))
            || !self.lexicals.escaping_our_lexical_names.is_empty()
        {
            return false;
        }
        debug_assert!(
            self.topic_outside_env_stores_miss(code),
            "a store ahead of env holds the topic"
        );
        true
    }

    /// A `GetGlobal` of the topic `_`, when it takes the plain-env shortcut:
    /// the same value, gates and filter as that shortcut, minus the probes
    /// that run before it and cannot answer for `_` -- the routine-nested
    /// free-variable cache never holds the topic, `_` is neither of the magic
    /// names nor a private attribute, it is never package-qualified, and a
    /// running loop parameter named `_` lives in `env` like any other topic.
    /// `None` sends the read down the full arm.
    // Cost: O(d), d = env tiers walked.
    #[inline]
    pub(super) fn topic_read_shortcut(&self, code: &CompiledCode) -> Option<Value> {
        if !self.topic_lives_in_env(code) {
            return None;
        }
        match self.env().get_sym(crate::symbol::wk::topic()) {
            Some(val) if !val.is_nil() && !val.is_container_ref() && !val.is_lazy_thunk_value() => {
                Some(val.clone())
            }
            _ => None,
        }
    }

    /// The value a plain read of the topic `_` pushes while `_` is bound to a
    /// shared cell: an element of an array whose elements were handed out as
    /// containers (`.map`, `.grep` over it). The full arm finds the same cell
    /// in `env` and dereferences it; `None` leaves it to that arm when the
    /// cell holds anything that arm goes on to work on.
    // Cost: O(d), d = env tiers walked.
    #[inline]
    fn topic_cell_read(&self, code: &CompiledCode) -> Option<Value> {
        if !self.topic_lives_in_env(code) {
            return None;
        }
        let held = self.env().get_sym(crate::symbol::wk::topic())?;
        if !held.is_container_ref() {
            return None;
        }
        let val = held.deref_clone();
        (!val.is_nil()
            && !val.is_container_ref()
            && !val.is_lazy_thunk_value()
            && !val.is_hash_entry_ref_value()
            && !val.is_proxy_value())
        .then_some(val)
    }

    /// `$/[N]` for a numbered variable `$N` when `$/` is a List of Matches
    /// (`:g`), `None` for any other name or `$/`.
    // Cost: O(1) — a digit check, one env probe and one index.
    pub(crate) fn numbered_var_from_match_list(
        &self,
        code: &CompiledCode,
        name: &str,
    ) -> Option<Value> {
        if name.is_empty() || !name.bytes().all(|b| b.is_ascii_digit()) {
            return None;
        }
        // `$/` as the frame reads it: its own slot, or a shared cell.
        let slash = self.frame_match_topic(code)?;
        if slash.is_match_instance() {
            return None;
        }
        match slash.view() {
            ValueView::Array(items, _) => items.get(name.parse::<usize>().ok()?).cloned(),
            _ => None,
        }
    }
}
