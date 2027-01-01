use super::*;

impl Interpreter {
    /// Enter `cf`'s compilation unit: record it as the unit currently
    /// executing and hand back the caller's, which every exit path restores.
    ///
    /// This is what makes user-declared operator scoping lexical. `?FILE` is
    /// NOT usable for the same purpose: the env entry tracks the unit being
    /// *loaded*, so inside a module routine called at runtime it still names
    /// the main script. `EVAL` is the exception — it sets both, because an
    /// EVAL unit exists only at runtime (see `Interpreter::user_infix_override`
    /// and `runtime::note_eval_unit_parent`).
    ///
    /// `None` (an AOT-compiled body) means the main script.
    #[inline]
    pub(crate) fn enter_compilation_unit(&mut self, cf: &CompiledFunction) -> Symbol {
        // `CompiledFunction::source_file_sym` interns the declaring path ONCE
        // per routine. Going through the `&str` form re-hashed the whole path
        // (often 60+ bytes) on every named call (#7736).
        let unit = self.io.unit_of_source_sym(cf.source_file_sym());
        std::mem::replace(&mut self.current_unit, unit)
    }

    /// Snapshot the lexical pragma state (`use fatal`, `use strict`,
    /// `use newline`, `use MONKEY-TYPING`) before entering a function body.
    /// Must be paired with `restore_pragma_state` on every exit path to prevent
    /// the callee's pragmas from leaking into the caller's scope.
    ///
    /// In real Raku, pragmas are compile-time and lexically scoped per
    /// compilation unit.  mutsu approximates this at runtime: save on entry,
    /// restore on exit, so `use fatal` inside a sub never outlives that sub.
    #[inline]
    pub(super) fn save_pragma_state(
        &self,
    ) -> (bool, bool, crate::runtime::NewlineMode, bool, bool) {
        (
            self.module.fatal_mode,
            self.module.strict_mode,
            self.io.newline_mode,
            self.module.monkey_typing,
            self.module.lexical_fatal_mode,
        )
    }

    /// Restore pragma state saved by `save_pragma_state`.
    #[inline]
    pub(super) fn restore_pragma_state(
        &mut self,
        state: (bool, bool, crate::runtime::NewlineMode, bool, bool),
    ) {
        self.module.fatal_mode = state.0;
        self.module.strict_mode = state.1;
        self.io.newline_mode = state.2;
        self.module.monkey_typing = state.3;
        self.module.lexical_fatal_mode = state.4;
    }

    /// Carry a declared scalar `of` constraint onto a cell created while
    /// promoting that scalar for a closure or named-sub capture. Once a scalar
    /// is boxed, the cell is the authoritative write target and name metadata
    /// is not enough to protect writes from a different frame.
    pub(crate) fn register_container_cell_constraint_for_name(
        &mut self,
        value: &Value,
        name: &str,
    ) {
        // Bound to another variable's container, which has its own type.
        if self.scalar_is_rebound(name) {
            return;
        }
        self.register_container_cell_constraint_with(value, name, |this| {
            this.declared_scalar_type(name)
        });
    }

    /// [`Self::register_container_cell_constraint_for_name`] for a cell made
    /// from `code`'s own slot `idx`: its type is the slot's
    /// ([`Self::held_slot_scalar_type`]), not whatever the name finds.
    // Cost: as `held_slot_scalar_type`.
    pub(crate) fn register_held_slot_cell_constraint(
        &mut self,
        code: &CompiledCode,
        idx: usize,
        value: &Value,
        name: &str,
    ) {
        self.register_container_cell_constraint_with(value, name, |this| {
            this.held_slot_scalar_type(code, idx, name)
        });
    }

    fn register_container_cell_constraint_with(
        &mut self,
        value: &Value,
        name: &str,
        declared: impl FnOnce(&Self) -> Option<String>,
    ) {
        let ValueView::ContainerRef(cell) = value.view() else {
            return;
        };
        // Package cells received their declaration's metadata when created.
        // Capturing one must not attach a same-named caller's constraint.
        if self
            .our_package_scalar_cell(name)
            .is_some_and(|(_, own)| crate::gc::Gc::ptr_eq(&own, &cell))
        {
            return;
        }
        // `my Str @a` / `my Int %h` record the ELEMENT type under the
        // sigiled name; a cell holding the whole aggregate must not check
        // `@a = ()` against it (the typed container checks its elements).
        // A `&` variable holds nothing but code.
        let constraint = declared(self)
            .filter(|_| !name.starts_with(['@', '%']))
            .or_else(|| {
                // Not the container of the `$x` that `my &c := $x` shares.
                let own = || {
                    cell.descriptor_name()
                        .is_none_or(|own| own.as_str().starts_with('&'))
                };
                (name.starts_with('&') && own()).then(|| "Callable".to_string())
            });
        // A binding cell only leads to the variable's container: what the
        // declaration says about that one must not outlive a rebind (#25692).
        let cell = if name.starts_with(['@', '%', '&']) {
            cell.clone()
        } else {
            let held = Self::value_cell_of(&cell);
            // Another variable's container keeps its own type and default.
            if held.descriptor_name().is_some_and(|own| {
                own.as_str().trim_start_matches('$') != name.trim_start_matches('$')
            }) {
                return;
            }
            held
        };
        self.seed_container_cell_constraint(&cell, name, constraint);
    }

    /// Put `constraint` (the scalar `name`'s declared `of`-type) and `name`'s
    /// `is default` on the escaping `cell`.
    // Cost: O(1) expected (the default probe, none when no lexical
    // `is default` was ever declared).
    pub(crate) fn seed_container_cell_constraint(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        name: &str,
        constraint: Option<String>,
    ) {
        if let Some(constraint) = constraint {
            let display = if name.starts_with(['$', '@', '%', '&']) {
                name.to_string()
            } else {
                format!("${name}")
            };
            crate::value::register_container_constraint_named(cell, &constraint, &display);
        }
        self.register_container_cell_default_for_name(cell, name);
    }

    /// The `of`-type recorded for the scalar `name`, spelled bare or with its
    /// sigil.
    // Cost: O(1) expected (at most two env probes, none in a program that
    // declares no typed lexical).
    pub(super) fn declared_scalar_type(&self, name: &str) -> Option<String> {
        // A sigil-less spelling (how a scalar local is stored) has only the
        // one key: asking it twice interned and probed it twice (#18274).
        let bare = name.trim_start_matches('$');
        // The running code's own baked slot of this name writes no record
        // (ADR-21148 stage 2).
        if let Some(baked) = self.running_baked_scalar_type(bare) {
            return Some(baked);
        }
        self.var_type_constraint(name)
            .or_else(|| (bare.len() != name.len()).then(|| self.var_type_constraint(bare))?)
    }

    /// Say on `value`'s cell that it was made from the untyped scalar `name`,
    /// so an integer atomic reaching the container through any alias (an
    /// `is rw` parameter, a `:=` bind) can tell a plain Scalar from a native
    /// one whose type was never copied onto it (#12007).
    ///
    /// Only for a cell this very site created from `name`'s own slot, in the
    /// frame that declares it. Marking a cell that was merely *reached* by
    /// `name` -- a sibling closure's capture, a relayed `is rw` parameter, an
    /// alias -- would brand a native variable's container plain whenever the
    /// alias's own name carries no type, which refuses a correct program. A
    /// cell with an `of`-type is left alone: that type already answers, and a
    /// native one must never be marked.
    // Cost: O(1) expected (see `declared_scalar_type`).
    pub(crate) fn mark_fresh_cell_declared_untyped(&self, value: &Value, name: &str) {
        self.mark_fresh_cell_declared_untyped_with(value, name, |this| {
            this.declared_scalar_type(name).is_none()
        });
    }

    /// [`Self::mark_fresh_cell_declared_untyped`] for a cell made from
    /// `code`'s own slot `idx` ([`Self::held_slot_scalar_type`]).
    // Cost: as `held_slot_scalar_type`.
    pub(crate) fn mark_fresh_held_slot_cell_declared_untyped(
        &self,
        code: &CompiledCode,
        idx: usize,
        value: &Value,
        name: &str,
    ) {
        self.mark_fresh_cell_declared_untyped_with(value, name, |this| {
            this.held_slot_scalar_type(code, idx, name).is_none()
        });
    }

    fn mark_fresh_cell_declared_untyped_with(
        &self,
        value: &Value,
        name: &str,
        untyped: impl FnOnce(&Self) -> bool,
    ) {
        let ValueView::ContainerRef(cell) = value.view() else {
            return;
        };
        // `@`/`%`/`&` are no scalar containers, and a twigil names an
        // attribute (its class declares the type) or a dynamic / `our`
        // variable the atomics classify by another route.
        let plain = name
            .trim_start_matches('$')
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
            && !name.starts_with(['@', '%', '&'])
            && !crate::qualified::is_qualified_str(name);
        if plain && crate::value::lookup_container_constraint(&cell).is_none() && untyped(self) {
            cell.mark_declared_untyped();
        }
    }

    /// What a `Nil` stored through `cell` resets to: the container's own
    /// `is default`, else its `of` type object, else `Any` -- rakudo's
    /// `$!descriptor`, which belongs to the container whichever name (a sigilless
    /// alias, a `:=`-bound element) the write arrives through.
    // Cost: O(1).
    pub(crate) fn cell_nil_reset_value(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
    ) -> Value {
        if let Some(def) = cell.default_value() {
            return def;
        }
        // The weight of a QuantHash's element counts a `Nil` as 0 (`settle_weight`).
        if cell.may_have_side_edges() && crate::value::quanthash_weight_ref(cell).is_some() {
            return Value::NIL;
        }
        match crate::value::lookup_container_constraint(cell) {
            Some(tc) if tc != "Nil" => {
                let nominal = loan_env!(self, nominal_type_object_name_for_constraint(&tc));
                Value::package(Symbol::intern(&nominal))
            }
            _ => Value::package(crate::symbol::wk::any()),
        }
    }

    /// What a `Nil` assigned through the sigilless alias in slot `idx` decays
    /// to, or `None` when the slot is not such an alias.
    ///
    /// A sigilless name (`sub t(\p)`, `my \g := $f`) IS the container it was
    /// bound to, but mutsu reaches that container through the by-name
    /// `__mutsu_sigilless_alias::` chain rather than a shared cell, so the
    /// alias's own name carries none of the container's metadata. The decay
    /// must follow the chain to its root and use the ROOT's `is default`, its
    /// type object, or `Any` -- exactly what a direct `$root = Nil` stores
    /// (#11110; the cell-based aliases got the same rule in #9831).
    ///
    /// A `:D`-constrained root is left alone: its Nil assignment is an error,
    /// which the root's own store reports.
    // Cost: O(h) expected, h = alias-chain length (one env probe per hop).
    pub(crate) fn sigilless_alias_nil_decay(
        &mut self,
        code: &CompiledCode,
        idx: usize,
    ) -> Option<Value> {
        if !crate::env::closure_meta_keys_possible() {
            return None;
        }
        let first = code
            .alias_sym(idx)
            .and_then(|sym| self.env().get_sym(sym))
            .and_then(alias_target_name)?;
        self.sigilless_alias_root_nil_decay(first)
    }

    /// [`Self::sigilless_alias_nil_decay`] for a store that reaches the alias
    /// by name (a closure writing a captured sigilless name via `SetGlobal`).
    // Cost: O(h) expected, h = alias-chain length.
    pub(crate) fn sigilless_alias_nil_decay_by_name(&mut self, name: &str) -> Option<Value> {
        if !crate::env::closure_meta_keys_possible() {
            return None;
        }
        let first = self
            .env()
            .get_sym(runtime::sigilless_alias_key(name))
            .and_then(alias_target_name)?;
        self.sigilless_alias_root_nil_decay(first)
    }

    /// Follow the sigilless alias chain from `first` to its root and decay a
    /// `Nil` against the root's container (see
    /// [`Self::sigilless_alias_nil_decay`]).
    // Cost: O(h) expected, h = alias-chain length.
    fn sigilless_alias_root_nil_decay(&mut self, first: String) -> Option<Value> {
        let mut root = first;
        let mut seen = std::collections::HashSet::new();
        while seen.insert(root.clone()) {
            match self
                .env()
                .get_sym(runtime::sigilless_alias_key(&root))
                .and_then(alias_target_name)
            {
                Some(next) => root = next,
                None => break,
            }
        }
        // A `:=` to an element (`my $r := @a[0]`) records an internal temp as
        // its alias root, not a variable: the element's cell is the container
        // there, and carries its own default (#9831).
        if root.starts_with(['@', '%', '&']) || root.contains("__mutsu") {
            return None;
        }
        if let Some(def) = self.var_default(&root) {
            return Some(def.clone());
        }
        let constraint = self
            .running_baked_scalar_type(&root)
            .or_else(|| self.var_type_constraint(&root));
        match constraint {
            Some(constraint) if self.constraint_refuses_nil(&constraint) => None,
            Some(constraint) if constraint == "Nil" => None,
            Some(constraint) => Some(self.typed_scalar_nil_seed_value(&root, &constraint)),
            None => Some(self.reset_nil_untyped_scalar(&root, Value::NIL)),
        }
    }

    /// Carry a declared scalar's `is default(...)` onto the cell it was just
    /// promoted to, for the same reason the `of`-type travels
    /// ([`Self::register_container_cell_constraint_for_name`]): once the
    /// scalar is boxed, a `Nil` stored through an alias of it (an `is rw`
    /// parameter, a `for` alias, a `:=` binding) must decay to the
    /// container's default, which no alias name carries (#9831).
    // Cost: O(1) expected (at most two env probes, none when no lexical
    // `is default` was ever declared).
    pub(crate) fn register_container_cell_default_for_name(
        &self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        name: &str,
    ) {
        if !self.types.has_var_defaults() {
            return;
        }
        let def = self
            .var_default(name)
            .or_else(|| self.var_default(name.trim_start_matches('$')));
        if let Some(def) = def {
            cell.set_default(def.clone());
        }
    }

    /// Assigns `val` to the element the deferred `token` stands for, which is
    /// created here with the containers on its way, and answers its container.
    // Cost: O(k) plus the type check of `val`, k = the token's path length.
    pub(crate) fn store_into_missing_element(
        &mut self,
        token: &Value,
        val: Value,
    ) -> Result<crate::gc::Gc<crate::value::ContainerCell>, RuntimeError> {
        if let Some(terminal) = self.entry_terminal(token)? {
            // Another name of the element may have created it already.
            if let Some(cell) = terminal.peek().and_then(|slot| match slot.view() {
                ValueView::ContainerRef(cell) => Some(cell.clone()),
                _ => None,
            }) {
                let val = self.element_store_through_cell(&cell, val)?;
                Value::store_through_cell(&cell, &val);
                return Ok(cell);
            }
            return self.materialize_entry_cell(&terminal, val);
        }
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(token.clone()));
        Value::store_through_cell(&cell, &val);
        Ok(cell)
    }

    /// Materialize a deferred vivification token's terminal slot into a fresh
    /// shared `ContainerCell` holding `val`, and install it at the slot.
    ///
    /// The cell carries the container's element constraint (ADR-0036 slice 4)
    /// and this first write is checked against it, so a `:=` bind to a slot
    /// that did not exist yet (`my Str @a; my $r := @a[5]; $r = 42`) is
    /// refused exactly like the in-range bind and the direct store are. The
    /// terminal is only written when the check passes.
    pub(crate) fn materialize_entry_cell(
        &mut self,
        terminal: &crate::value::EntryTerminal,
        val: Value,
    ) -> Result<crate::gc::Gc<crate::value::ContainerCell>, RuntimeError> {
        let cell = crate::gc::Gc::new(crate::value::ContainerCell::new(Value::NIL));
        self.store_first_element_value(&cell, terminal, val)?;
        terminal.insert(Value::container_ref(cell.clone()));
        Ok(cell)
    }

    /// [`Self::materialize_entry_cell`] for the captured variable `name`, whose
    /// cell the declaring frame shares: that cell holds the token, and becomes
    /// the container of the element itself. `false`, with nothing done, when
    /// the variable has no such cell or the element exists by now.
    // Cost: O(d) lookups, d = env tiers walked, plus the type check of `val`.
    pub(super) fn materialize_entry_in_captured_cell(
        &mut self,
        name: &str,
        name_sym: Symbol,
        terminal: &crate::value::EntryTerminal,
        val: Value,
    ) -> Result<bool, RuntimeError> {
        let Some(held) = self.unit_lexical_slot(name, Some(name_sym)) else {
            return Ok(false);
        };
        let ValueView::ContainerRef(cell) = held.view() else {
            return Ok(false);
        };
        self.materialize_entry_in_cell(&cell, terminal, val)
    }

    /// Makes `cell` (the one at the end of the chain, when it is a binding
    /// cell), which holds the token of the element `terminal` stands for, the
    /// container of that element. `false`, with nothing done, when it holds
    /// something else or the element exists by now.
    // Cost: O(c) plus the type check of `val`, c = cells on the chain.
    pub(crate) fn materialize_entry_in_cell(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        terminal: &crate::value::EntryTerminal,
        val: Value,
    ) -> Result<bool, RuntimeError> {
        let cell = Self::value_cell_of(cell);
        if !cell.load().is_hash_entry_ref_value() || terminal.peek().is_some() {
            return Ok(false);
        }
        // The store through the cell puts it at the element's place.
        self.store_first_element_value(&cell, terminal, val)?;
        Ok(true)
    }

    /// The first store into `cell`, the container of the element `terminal`
    /// stands for, with the element's default and type.
    // Cost: O(1) plus the type check of `val`.
    pub(super) fn store_first_element_value(
        &mut self,
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
        terminal: &crate::value::EntryTerminal,
        val: Value,
    ) -> Result<(), RuntimeError> {
        if let Some(default) = terminal.declared_default() {
            cell.set_default(default);
        }
        // `$r = Nil` restores the element's default.
        let val = if val.is_nil() {
            terminal.unwritten_read()
        } else {
            val
        };
        let val = match terminal.element_constraint() {
            Some((ty, owner)) => {
                crate::value::register_element_constraint(cell, &ty, &owner);
                self.coerce_container_cell_store(cell, val)?
            }
            None => val,
        };
        Value::store_through_cell(cell, &val);
        Ok(())
    }

    /// Enforce a NAME-keyed scalar's registered `var_type_constraint` before a
    /// write reaches it through the `__mutsu_sigilless_alias::` forward chain
    /// (a sigilless `\x := $a` bind, a sigilless routine parameter aliasing a
    /// caller variable, or a `for LIST -> \x, $value {}` loop-param bind).
    ///
    /// A DIRECT write to a typed scalar's own slot is already checked at its
    /// `SetLocal`/expression-assignment chokepoint (which consults
    /// `var_type_constraint(name)` for that variable's OWN name). But when the
    /// write instead reaches the typed variable *through* a sigilless alias —
    /// `x`'s own name carries no constraint, so that chokepoint sees nothing —
    /// the forward chain walk mirrors the raw value into the alias target's
    /// storage with no check at all
    /// (see `todo/deep/sigilless-alias-assignment-skips-type-constraint.md`).
    /// This closes that gap by re-running the SAME name-keyed constraint
    /// lookup against the alias TARGET's name at the point the value is
    /// mirrored into its storage, so it fires uniformly regardless of which of
    /// mutsu's several alias-propagation call sites performs the write.
    ///
    /// Cheap on the untyped-variable common case: `var_type_constraint` is a
    /// plain name-keyed map lookup, and every caller of this function is
    /// already gated behind a "has any sigilless alias ever been created"
    /// fast-path check, so a program with no sigilless binds pays nothing.
    pub(super) fn check_sigilless_alias_target_constraint(
        &mut self,
        target_name: &str,
        val: &Value,
    ) -> Result<(), RuntimeError> {
        if target_name.starts_with(['@', '%', '&']) {
            return Ok(());
        }
        let Some(constraint) = loan_env!(self, var_type_constraint(target_name)) else {
            return Ok(());
        };
        if matches!(constraint.as_str(), "Any" | "Mu") {
            return Ok(());
        }
        // `$!a := v` under `\v`: nothing is written to `v`, which holds this very
        // array. Its constraint is the one of the array's elements.
        if self
            .env()
            .get(target_name)
            .is_some_and(|held| held.deref_container().same_binding(&val.deref_container()))
        {
            return Ok(());
        }
        // A bound alias may itself hold a `ContainerRef` cell (a further bind
        // layered on top); the constraint applies to the CONTAINED value.
        let check_val = val.deref_container();
        if check_val.is_nil() {
            return Ok(());
        }
        if !self.declared_type_accepts(&constraint, &check_val)? {
            return Err(self.type_check_assignment_failure(target_name, &constraint, &check_val));
        }
        Ok(())
    }

    /// Build a Backtrace Value from a pre-formatted backtrace string.
    /// Parses the string lines to extract frame info (best-effort).
    /// `is_runtime` stamps the result — see
    /// [`Self::build_backtrace_value_with_runtime`].
    pub(crate) fn backtrace_value_from_string_with_runtime(
        bt_str: &str,
        is_runtime: bool,
    ) -> Value {
        use std::collections::HashMap;

        let mut frames = Vec::new();
        for line in bt_str.lines() {
            let trimmed = line.trim();
            // Parse lines like "  in sub foo at file.raku line 5"
            // or "  in block <unit> at -e line 1"
            let subname;
            let rest;
            if let Some(after_sub) = trimmed.strip_prefix("in sub ") {
                if let Some(at_pos) = after_sub.find(" at ") {
                    subname = after_sub[..at_pos].to_string();
                    rest = &after_sub[at_pos..];
                } else {
                    subname = after_sub.to_string();
                    rest = "";
                }
            } else if let Some(after_block) = trimmed.strip_prefix("in block ") {
                if let Some(at_pos) = after_block.find(" at ") {
                    subname = after_block[..at_pos].to_string();
                    rest = &after_block[at_pos..];
                } else {
                    subname = after_block.to_string();
                    rest = "";
                }
            } else {
                continue;
            }

            let mut file = String::new();
            let mut line_no: i64 = 0;
            if let Some(at_rest) = rest.strip_prefix(" at ") {
                if let Some(line_pos) = at_rest.rfind(" line ") {
                    file = at_rest[..line_pos].to_string();
                    if let Ok(n) = at_rest[line_pos + 6..].parse::<i64>() {
                        line_no = n;
                    }
                } else {
                    file = at_rest.to_string();
                }
            }

            let mut frame_attrs = HashMap::new();
            frame_attrs.insert("is-block".to_string(), Value::truth(subname.is_empty()));
            frame_attrs.insert("subname".to_string(), Value::str(subname));
            frame_attrs.insert("file".to_string(), Value::str(file));
            frame_attrs.insert("line".to_string(), Value::int(line_no));
            frames.push(Value::make_instance(
                crate::sym!("Backtrace::Frame"),
                frame_attrs,
            ));
        }

        let mut bt_attrs = HashMap::new();
        bt_attrs.insert("frames".to_string(), Value::array(frames));
        bt_attrs.insert("text".to_string(), Value::str(bt_str.to_string()));
        // Parsed from a captured backtrace string -- runtime unless the caller
        // says otherwise (a compile-time diagnosis; see the sibling builder).
        bt_attrs.insert("is-runtime".to_string(), Value::truth(is_runtime));
        Value::make_instance(crate::sym!("Backtrace"), bt_attrs)
    }

    /// Attach the current call-stack backtrace (string form on the error, and
    /// structured `Backtrace` + line/file attributes on the exception instance
    /// if any) to a runtime error that does not carry one yet. `die`/`fail`
    /// build theirs at the throw site; this generalizes the same information to
    /// every other runtime error (method-not-found, type-check, ...) so CLI
    /// output and `$!.backtrace` report the failing line for all of them.
    // Cost: O(1) amortized; the backtraces render only when read (see
    // `attach_lazy_backtrace_to_error`).
    pub(super) fn attach_backtrace_to_error(&self, err: &mut RuntimeError) {
        self.attach_lazy_backtrace_to_error(err, &[]);
    }

    /// `X::ControlFlow::Return` (out of dynamic scope) for a `return` signal
    /// whose lexical target routine is no longer on the call stack, carrying
    /// the backtrace of where it surfaced. The signal itself carries none (a
    /// `return` is a control signal, not an error, until nothing catches it),
    /// so every site that turns an escaped signal into this error attaches one
    /// here, as rakudo reports it.
    // Cost: O(1) amortized, as `attach_backtrace_to_error`.
    pub(crate) fn dead_return_error(&self) -> RuntimeError {
        let mut err = RuntimeError::controlflow_return(true);
        self.attach_backtrace_to_error(&mut err);
        err
    }
}

/// The `is default(...)` of the container `slot` aliases, when `slot`
/// holds a shared cell that carries one.
// Cost: O(1).
pub(crate) fn container_cell_default(slot: &Value) -> Option<Value> {
    match slot.view() {
        ValueView::ContainerRef(cell) => cell.default_value(),
        _ => None,
    }
}

// Cost: O(1).
fn alias_target_name(v: &Value) -> Option<String> {
    match v.view() {
        ValueView::Str(name) => Some(name.to_string()),
        _ => None,
    }
}

/// Empty a shared array in place, with no other thread reading it meanwhile.
// Cost: O(n), n = elements, plus `hand_over_before_clear`'s.
pub(super) fn clear_array_node(node: &crate::gc::Gc<crate::value::ArrayData>) {
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire(
        crate::gc::Gc::as_ptr(node) as usize,
    );
    super::vm_for_source_detach::hand_over_before_clear(node);
    // SAFETY: aliased in-place clear of a shared container under its stripe;
    // see `gc_contents_mut`.
    unsafe { crate::value::gc_contents_mut(node).clear_items() };
}

/// [`clear_array_node`] of a hash.
// Cost: O(n), n = entries.
pub(super) fn clear_hash_node(node: &crate::gc::Gc<crate::value::HashData>) {
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire(
        crate::gc::Gc::as_ptr(node) as usize,
    );
    // SAFETY: as in `clear_array_node`.
    unsafe { crate::value::gc_contents_mut(node).map.clear() };
}

/// Slice 2a: clear the aggregate held inside a shared `ContainerRef` cell
/// (`undefine @ary` where `my $r = @ary` promoted `@ary` to a cell). The
/// aggregate itself is emptied, so every holder of it observes the clear; a
/// copy (`my @copy = @ary`) has a node of its own.
// Cost: O(e), e = elements dropped.
pub(super) fn clear_aggregate_cell(cell: &crate::gc::Gc<crate::value::ContainerCell>) {
    let _structure = crate::value::container_lock::ContainerStructGuard::acquire_for_celled(cell);
    let mut guard = cell.lock().unwrap();
    if (*guard)
        .with_array_mut(|arc, _| {
            super::vm_for_source_detach::hand_over_before_clear(arc);
            crate::value::gc_data_mut(arc).clear_items()
        })
        .is_none()
        && (*guard)
            .with_hash_mut(|arc| crate::value::gc_data_mut(arc).map.clear())
            .is_none()
    {
        *guard = Value::NIL;
    }
}

impl crate::runtime::io_state::IoState {
    /// The compilation-unit key for a routine/closure's recorded source file.
    /// `None` (AOT-compiled) and `Some(program_path)` (compiled on the fly from
    /// the running script) are the same unit: the main script.
    #[inline]
    pub(crate) fn unit_of_source(&self, source_file: Option<&str>) -> Symbol {
        match (source_file, self.program_path.as_deref()) {
            (None, _) => crate::runtime::main_unit(),
            (Some(file), Some(prog)) if file == prog => crate::runtime::main_unit(),
            (Some(file), _) => Symbol::intern(file),
        }
    }
}
