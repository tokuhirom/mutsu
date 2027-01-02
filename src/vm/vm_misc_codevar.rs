use super::*;
use crate::compiler::Compiler;
use crate::compiler::lex_scope::OuterResolution;

/// Whether `value` is an Array or a Hash that no Scalar holds.
// Cost: O(1).
fn is_plain_aggregate(value: &Value) -> bool {
    match value.view() {
        ValueView::Array(_, kind) => !kind.is_itemized(),
        ValueView::Hash(..) => !value.hash_is_itemized(),
        _ => false,
    }
}

impl Interpreter {
    pub(super) fn exec_get_capture_var_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<u32>,
    ) {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // A frame that binds its own `$/` (`-> $/ { "$<x>" }`, a
        // `method foo($/)`) reads the captures through it: the env's `<x>`
        // entry is whatever match ran last anywhere.
        if let Some(key) = name.strip_prefix('<').and_then(|s| s.strip_suffix('>'))
            && let Some(local) = match slot {
                Some(slot) => Some(self.locals[slot as usize].deref_container()),
                None => self.frame_local_match_var(code),
            }
            && local.is_match_instance()
        {
            let val = self.match_capture_at_key(local, key);
            self.stack.push(val);
            return;
        }
        let val = if let Some(shared) = self.shared_match_var()
            && let Some(key) = name.strip_prefix('<').and_then(|s| s.strip_suffix('>'))
            && (shared.is_match_instance() || shared.is_nil())
        {
            // `Nil<k>` would answer `Any`.
            if shared.is_nil() {
                Value::NIL
            } else {
                self.match_capture_at_key(shared, key)
            }
        } else if let Some(v) = self.env().get_sym(code.const_sym(name_idx)).cloned() {
            v
        } else if let Some(key) = name.strip_prefix('<').and_then(|s| s.strip_suffix('>'))
            // `$<name>` is sugar for `$/<name>`, so it must read `$/` the same way
            // the `$/` variable itself does: the local slot when one exists (e.g.
            // a `method foo($/)` parameter), falling back to env. Reading env
            // directly diverged from `$/` — a nested regex op (`.subst`, `~~`)
            // inside an action writes env `/` to its own (possibly failed) match,
            // clobbering `$<name>` to `Any` while `$/<name>` still saw the intact
            // param slot (YAMLish `plain` action; t/capture-var-topic-slot.t).
            && let Some(match_val) = self.frame_match_topic(code)
        {
            match match_val.view() {
                ValueView::Hash(map) => map.get(key).cloned().unwrap_or(Value::NIL),
                // `$/` is Nil after a failed match (`clear_match_state`). Nil's
                // native `AT-KEY` answers an undefined `Any` type object (its
                // ordinary Cool-autoboxing behavior), not `Nil` itself — so
                // `$<name>` after a failed match must short-circuit here
                // rather than round-trip through AT-KEY.
                ValueView::Nil => Value::NIL,
                _ => self.match_capture_at_key(match_val, key),
            }
        } else {
            Value::NIL
        };
        self.stack.push(val);
    }

    /// The value of a `$/` that a closure captured, so that it lives in a cell.
    /// A match in the closure stores there, and the `$0` and `$<k>` entries of
    /// this frame's env, which its own matches wrote, know nothing of it
    /// (#25026).
    // Cost: O(1), one env probe.
    pub(super) fn shared_match_var(&self) -> Option<Value> {
        let held = self.env().get_sym(crate::sym!("/"))?;
        held.is_container_ref().then(|| held.deref_container())
    }

    /// `$<key>` on the frame's `$/`: the named capture, read the way the
    /// `$/<key>` subscript reads it ([`Value::match_named_capture`]). Only a
    /// receiver whose class declares its own `AT-KEY` (a `Match` subclass that
    /// overrides it), or one that is not a Match at all, is asked through the
    /// method.
    ///
    /// Cost: O(1) average for a Match: one `AT-KEY` override probe and one
    /// named-capture map probe.
    pub(super) fn match_capture_at_key(&mut self, topic: Value, key: &str) -> Value {
        // A lazy Match names its dispatch class without a `view()`, which
        // would materialize every capture (#12917).
        let overridden = if topic.is_lazy_match_value() {
            self.has_user_method_including_role(topic.match_dispatch_class(), "AT-KEY")
        } else {
            match topic.view() {
                ValueView::Instance { class_name, .. } => {
                    self.has_user_method_including_role(class_name.as_str(), "AT-KEY")
                }
                _ => true,
            }
        };
        if !overridden && topic.is_match_instance() {
            return topic.match_named_capture(key);
        }
        self.try_compiled_method_or_interpret(topic, "AT-KEY", vec![Value::str(key.to_string())])
            .unwrap_or(Value::NIL)
    }

    /// The `&name` TERM's value when the executing frame itself binds it: a
    /// `&`-sigil lexical (`my &op`, a `&op` parameter) in this chunk's local
    /// slots, or a frame-lexical `my sub`. `None` means the name is not bound
    /// by this frame and resolves through the env/registry
    /// (`resolve_code_var`). Shared by `GetCodeVar` and every meta-op that
    /// names its operator as `&name` (`»[&op]«`, `[[&op]]`), so a `&op`
    /// parameter -- which lives only in a local slot, never in the env --
    /// is found the same way everywhere (#9464).
    ///
    /// Cost: O(1), one hashed `find_local_slot` probe plus one
    /// `lexical_routine` probe.
    pub(super) fn frame_amp_callable(&self, code: &CompiledCode, name: &str) -> Option<Value> {
        self.frame_amp_callable_at(code, name, None)
    }

    /// [`Self::frame_amp_callable`] with the `&name` slot already resolved by
    /// the compiler (`OpCode::GetCodeVarLocal`), which replaces the by-name
    /// probe: that probe answers the FIRST same-named slot, not the one in
    /// scope at the read.
    ///
    /// Cost: O(1).
    pub(super) fn frame_amp_callable_at(
        &self,
        code: &CompiledCode,
        name: &str,
        slot: Option<usize>,
    ) -> Option<Value> {
        // `&cb` reads a `&`-sigil LEXICAL first when this frame has one — a
        // `&f` parameter lives in a local slot under its sigiled name, and
        // `resolve_code_var` only ever consults the env, which a slot-only bind
        // never reaches (a `:&cb` named param read back as Nil). Checked
        // against the executing frame's own `code.locals`, so it can never
        // pick up an enclosing frame's slot numbering.
        let slot = slot.or_else(|| {
            crate::runtime::dispatch_key::with_amp_name(name, |amp| self.find_local_slot(code, amp))
        });
        if let Some(slot) = slot.filter(|&slot| slot < self.locals.len()) {
            // Read through a shared cell (ADR-0055 §7.3): `&cb` as a VALUE
            // (`.defined`, `~~ Callable`, passed as an argument) must be the
            // callable, not the cell holding it.
            let slot_val = self.locals[slot].clone().into_deref();
            if !slot_val.is_nil() {
                return Some(slot_val);
            }
        }
        // ADR-0113: a frame-lexical `my sub` is in no registry; this chunk's
        // lexical table builds its code object.
        if !code.lexical_routines.is_empty()
            && let Some(sym) = Symbol::lookup(name)
            && let Some(val) = self.frame_lexical_code_object(code, sym)
        {
            return Some(val);
        }
        None
    }

    /// The routine that `name` means past a `&name` variable of a scope around
    /// the package the running code stands in.
    // Cost: as `resolve_code_var`.
    pub(super) fn routine_past_variable(&self, name: &str) -> Option<Value> {
        let routine = self.resolve_code_var_unshadowed(name);
        matches!(routine.view(), ValueView::Sub(_)).then_some(routine)
    }

    /// The code object of the `my sub` the constant `name_idx` names, when
    /// `code` itself declares one. It is what the chunk's own `&name` means,
    /// whatever an enclosing caller bound under that name in env: a method that
    /// declares `my sub process` and passes `&process` to a callback
    /// `-> &process {...}`, re-entered from inside such a callback (another
    /// invocant), saw the outer invocation's `&process` instead of its own.
    // Cost: O(p), p = the chunk's `sub` plans; plus `own_routine_reference` and
    // the capture of this activation when there is one.
    pub(super) fn own_declared_routine(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Option<Value> {
        let sym = code.const_sym(name_idx);
        if crate::qualified::is_qualified(sym) {
            return None;
        }
        code.sub_decl_plans_named(sym).next()?;
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        let own = self.own_routine_reference(code, name, sym);
        // The code object closes over this activation (#12692).
        (!own.is_nil()).then(|| self.capture_lexsub_activation(code, own))
    }

    // Cost: O(1) for a `&`-sigil local (one hashed `find_local_slot` probe);
    // O(s + f) for a registered routine, s = visible env names that are not
    // plain user lexicals, f = the routine's free vars: its code object carries
    // a filtered capture (`routine_code_object_env`), not the live env tier.
    // A non-local read also scans the chunk's own declarations, O(p + t),
    // p = its `sub` plans, t = its `regex`/`token`/`rule` plans.
    pub(super) fn exec_get_code_var_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        slot: Option<usize>,
    ) -> Result<(), RuntimeError> {
        let name = crate::vm::vm_value_helpers::const_str(code, name_idx);
        // A `&name` read is a lookup of `name` (ADR-21203).
        self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
            code.const_sym(name_idx),
        ));
        // `&DEFINITE`, `&WHAT`, ...: the setting routine's compiled `Sub`, made
        // on first use (ADR-20164).
        self.warm_setting_sub(name)?;
        let name_is_qualified = crate::qualified::is_qualified(code.const_sym(name_idx));
        // `&!f`: the private code attribute of `self`, read from its own
        // storage slot so a same-named `$!f` cannot answer for it (#17272).
        if let Some(attr) = name.strip_prefix('!')
            && !attr.is_empty()
            && !crate::qualified::is_qualified_str(attr)
            && !name_is_qualified
            && let Some(val) = self.read_attr_cell_by_key(
                self.attr_access_self(code),
                None,
                Symbol::intern(attr),
                true,
                '&',
            )
            && !val.is_nil()
        {
            self.stack.push(val);
            return Ok(());
        }
        if name.starts_with('!') {
            self.refuse_type_object_attribute(code.const_sym(name_idx))?;
        }
        if let Some(val) = self.frame_amp_callable_at(code, name, slot) {
            let val = self.keep_composition_scope(val);
            self.stack.push(val);
            return Ok(());
        }
        // A block-declared routine this closure captured from the activation
        // that created it (ADR-12529 phase 2, `block_lexsubs.rs`), unless the
        // read means a routine of an inner block that hides it.
        let hides_held = slot == Some(OpCode::NO_CODE_SLOT as usize);
        if !hides_held
            && !code.code_var_upvalue_reads.is_empty()
            && let Some(&(_, index)) = code
                .code_var_upvalue_reads
                .iter()
                .find(|(idx, _)| *idx == name_idx)
            && let Some(val) = self.code_var_upvalue(code, index, name_idx)
        {
            self.stack.push(val);
            return Ok(());
        }
        if !hides_held
            && let Some(val) = self.enclosing_lexsub_binding(code, code.const_sym(name_idx))
        {
            self.stack.push(val);
            return Ok(());
        }
        if let Some(own) = self.own_declared_routine(code, name_idx) {
            let own = self.keep_composition_scope(own);
            self.stack.push(own);
            return Ok(());
        }
        // So is a `my regex` / `token` / `rule` declared in this chunk: it is
        // the scope's `&name`, which an outer `my &name` does not shadow
        // (#17878).
        if !name_is_qualified
            && code
                .token_decl_plans
                .iter()
                .any(|p| p.name.as_str() == name)
            && let own = self.resolve_code_var_unshadowed(name)
            && !own.is_nil()
        {
            self.stack.push(own);
            return Ok(());
        }
        // A routine of the package the code stands in hides the variable.
        if hides_held && let Some(own) = self.routine_past_variable(name) {
            let own = self.keep_composition_scope(own);
            self.stack.push(own);
            return Ok(());
        }
        // A routine's free `&name` is the binding visible at its declaration,
        // not a same-named `my &name` in the CALLER's env -- the value-read
        // twin of `CallOnCodeVar`'s lookup.
        let name_sym = code.const_sym(name_idx);
        let mut val = match self.declared_scope_amp_var_for(code, name, name_sym) {
            Some(v) => v,
            None if name_is_qualified && self.global_lacks_code_symbol(name) => Value::NIL,
            None => self.routine_reference(code, name, name_sym),
        };
        // The same module-scope lexical the bare-call path consults (see
        // `lexical_amp_var_callable`): an imported CODE variable outlives its
        // `env` entry only in `module_scope_lexicals`, so `&f()` written in a
        // routine of the importing compunit needs it too, not just `f()`.
        if val.is_nil()
            && !name_is_qualified
            && let Some(found) = self.module_scope_lexical(&format!("&{name}"))
        {
            val = found.into_deref();
        }
        // Compound control blocks execute inline and therefore do not install
        // `&?BLOCK` in the ordinary lexical environment. When the compiler has
        // materialized such a block (for recursive use), the construct places
        // it on the block stack while its inline body runs. Keep ordinary
        // lexical resolution first: real closures carry the precise weak
        // self-reference needed by `.leave` and other identity-sensitive APIs.
        if val.is_nil()
            && name == "?BLOCK"
            && let Some(block) = self.block_stack_top()
        {
            val = block;
        }
        // Fallback for fast-path method dispatch (skip_env_setup=true):
        // &!attr is not set in env, so read directly from self's instance
        // attributes when available.
        if val.is_nil()
            && let Some(attr_val) = self.self_private_code_attr(name)
        {
            val = attr_val;
        }
        // A routine declared below the BEGIN-time code that reads it (#9927),
        // or an operator that nobody declared (#24834).
        if val.is_nil()
            && !name_is_qualified
            && (self.begin_time_hides(name)
                || self.control.in_begin_time()
                    && crate::runtime::undeclared_routines::operators::needs_declaration(name))
        {
            let line = i64::from(self.current_source_line().unwrap_or(0));
            return Err(
                crate::runtime::undeclared_routines::no_compile_time_value_error(name, line),
            );
        }
        // In Raku, &foo for an undefined routine is a compile-time error.
        // We approximate this at runtime, but only inside EVAL context
        // to avoid breaking code that relies on &name returning Nil for
        // non-existent routines (e.g. custom EXPORT mechanisms).
        if val.is_nil()
            && !name_is_qualified
            && !name.starts_with('?')
            && !name.starts_with('*')
            && matches!(
                self.env().get("__mutsu_in_eval").map(Value::view),
                Some(ValueView::Bool(true))
            )
        {
            let env_key = format!("&{}", name);
            let is_declared = self.env().contains_key(&env_key);
            if !is_declared {
                let suggestions = self.types.suggest_routine_names(name);
                return Err(RuntimeError::undeclared_routine_symbols(
                    name,
                    format!("Undeclared routine:\n    {} used at line 1", name),
                    suggestions,
                ));
            }
        }
        // `&name` of a routine a top-level `use` BELOW this read imports:
        // nothing else resolved the name, and Raku binds the `use` at compile
        // time.
        if val.is_nil()
            && !name_is_qualified
            && let Some(late) = self.unit_late_import(name)
        {
            val = match late {
                crate::runtime::lexical_imports::LexicalImport::Code(value) => value,
                crate::runtime::lexical_imports::LexicalImport::Routine(def) => {
                    self.sub_value_from_function_def((*def).clone())
                }
            };
        }
        // `&infix:<word>` for a word-shaped operator nothing declares: the
        // by-name operator reference resolves for ANY spelling, but rakudo
        // rejects an undeclared one (`EVAL '&infix:<not-an-op>'` throws, which
        // Test::Stream's `cmp-ok` relies on to report "Could not use ...").
        // Symbolic operators are not checked: the builtin table is not an
        // exhaustive oracle for them.
        if !val.is_nil()
            && !name_is_qualified
            && matches!(
                self.env().get("__mutsu_in_eval").map(Value::view),
                Some(ValueView::Bool(true))
            )
            && let Some(word) = name
                .strip_prefix("infix:<")
                .and_then(|rest| rest.strip_suffix('>'))
            // A word, not the symbolic `-`: at least one letter.
            && word.chars().any(|c| c.is_ascii_lowercase())
            && word.chars().all(|c| c.is_ascii_lowercase() || c == '-')
            && !crate::parser::is_known_word_infix(word)
            && !self.env().contains_key(&format!("&{name}"))
            && self.resolve_function(name).is_none()
            && !self.has_proto(name)
            && !self.has_multi_candidates_unindexed(name)
        {
            let suggestions = self.types.suggest_routine_names(name);
            return Err(RuntimeError::undeclared_routine_symbols(
                name,
                format!("Undeclared routine:\n    &{} used at line 1", name),
                suggestions,
            ));
        }
        // A package-qualified `&Pkg::name` that resolves to nothing is the `Any`
        // type object in raku, not `Nil` — a package's symbol table simply has
        // no such entry, which is a different thing from "explicitly absent".
        // The distinction is observable through method dispatch: `Any.assuming`
        // raises X::Method::NotFound naming `assuming`, whereas `Nil` absorbs
        // any method it does not define (S32-exceptions/misc.t asserts the
        // former for `&A::b.assuming($a)`, where `b` is a *method* and so is not
        // in `A`'s `&`-symbols). Unqualified `&name` keeps returning Nil — custom
        // `EXPORT` routines probe it that way.
        // A `&Pkg::name` the package stash holds but no registered routine
        // answers by that name: an exported multi read through its export
        // package (`&Test::EXPORT::DEFAULT::ok`, which Test::Fluent binds to
        // constants) is the `Pkg::<&name>` entry.
        if val.is_nil()
            && name_is_qualified
            && let Some((package, short)) =
                crate::qualified::split_qualified(code.const_sym(name_idx))
        {
            let key = format!("&{short}");
            let entry = match self.package_stash_symbol(package.as_str(), &key) {
                Some(entry) => entry,
                // Not answerable per key: read the package's whole stash.
                None => {
                    let stash = self.package_stash_value(package.as_str());
                    crate::builtins::map_hash_coerce::stash_symbols(&stash).and_then(|symbols| {
                        match symbols.view() {
                            ValueView::Hash(map) => map.get(&key).cloned(),
                            _ => None,
                        }
                    })
                }
            };
            if let Some(entry) = entry.map(|e| e.deref_container())
                && crate::runtime::types::value_is_defined(&entry)
            {
                val = entry;
            }
        }
        if val.is_nil() && name_is_qualified {
            val = Value::package(crate::symbol::wk::any());
        }
        // A `&*name` no frame in the dynamic scope declares (and no
        // `PROCESS::<&name>`) is the lazy X::Dynamic::NotFound Failure, as a
        // `$*name` read is (`GetGlobal`'s miss branch, whose
        // `dynamic_declared_sym` exception it shares).
        if val.is_nil()
            && name.starts_with('*')
            && !crate::runtime::utils::is_builtin_dynamic_var(name)
            && !code
                .dynamic_declared_sym
                .contains(&code.const_sym(name_idx))
        {
            val = self.fail_error_to_failure_value(
                &crate::runtime::utils::dynamic_not_found_error(&format!("&{name}")),
            );
        }
        self.stack.push(val);
        Ok(())
    }

    pub(super) fn exec_indirect_code_lookup_op(&mut self, code: &CompiledCode, name_idx: u32) {
        let func_name = code.const_sym(name_idx);
        // Pop the package name from the stack (result of evaluating the package expr)
        let package = self.stack.pop().unwrap_or(Value::NIL);
        // Construct a qualified name: "SETTING::OUTER::...::not"
        // resolve_code_var will strip pseudo-package prefixes and resolve to builtin
        let pkg_str = package.to_string_value();
        let qualified = if pkg_str.is_empty() {
            func_name
        } else {
            crate::qualified::qualified(Symbol::intern(&pkg_str), func_name)
        };
        let val = loan_env!(self, resolve_code_var(qualified.as_str()));
        self.stack.push(val);
    }

    /// The routine a `use` that the running frame itself ran binds `name` to,
    /// for a `&::($name)` there. It is the frame's own lexical, so it shadows
    /// a `&name` of the scopes around the frame's code and of its callers.
    // Cost: O(1) when no import scope is open; else O(s + r), s = the open
    // import scopes' sets, r = the routine stack's inlined blocks.
    fn indirect_name_imported_here(&self, code: &CompiledCode, name: &str) -> Option<Value> {
        if self.module.import_scope_stack.is_empty()
            || !code.is_routine
            || crate::qualified::is_qualified_str(name)
        {
            return None;
        }
        let name = crate::symbol::Symbol::lookup(name)?;
        let chain = self.frame_import_sets();
        if chain.is_empty()
            || !code
                .local_slots_of(crate::runtime::dispatch_key::amp_sym(name))
                .is_empty()
        {
            return None;
        }
        self.lexical_import_code_object(&chain, name)
    }

    /// Execute symbolic variable dereference: $::("name"), @::("name"), %::("name").
    /// Pops the name string from the stack, prepends the sigil, and looks up the variable.
    ///
    /// The popped name can spell a pseudo-package the literal form resolves at
    /// compile time (`$::($outer)::x` is the same lookup as `$OUTER::x`), so this
    /// mirrors the prefix dispatch of `Compiler::emit_var_access`.
    pub(super) fn exec_symbolic_deref_op(
        &mut self,
        code: &CompiledCode,
        sigil_idx: u32,
        scopes_idx: u32,
    ) -> Result<(), RuntimeError> {
        let sigil = crate::vm::vm_value_helpers::const_str(code, sigil_idx).to_string();
        let name_val = self.stack.pop().unwrap_or(Value::NIL);
        let name = name_val.to_string_value();
        // `::('DYNAMIC')::('$*x')` is `$*x`: its name says where it is found.
        let (sigil, name) = match dynamic_variable_name(&sigil, &name) {
            Some((sigil, name)) => (sigil.to_string(), name.to_string()),
            None => (sigil, name),
        };
        // `$::('DYNAMIC')::x` is `$DYNAMIC::x`: an `is dynamic` variable of a
        // caller.
        if matches!(sigil.as_str(), "$" | "@" | "%")
            && let Some(bare) = name.strip_prefix("DYNAMIC::")
        {
            let key = format!("{sigil}{bare}");
            let val = self
                .dynamic_stash_keyed_value(code, &key)
                .unwrap_or_else(|| Self::no_such_symbol_failure(&key));
            self.stack.push(val);
            return Ok(());
        }
        // `CALLERS::('$_')` names the caller's `$_` exactly as `$::('CALLERS::_')`
        // and the literal `CALLERS::<$_>` do: a caller frame's variable, found
        // by walking the call stack, which the stash snapshot built below does
        // not hold (AkeTester's `$cwd //= CALLERS::('$_')`). The same goes for
        // `::('CALLER')::('$*bar')` (the routine frame holding `$*bar` is not on
        // the caller-env stack the snapshot reads), and for the lexical walks
        // `OUTER::`/`OUTERS::`/`UNIT::`, which the sigiled path answers against
        // the scope chain baked at this site. Move the sigil off the last
        // component and take the sigiled path.
        let (sigil, name) = {
            let walked = ["CALLERS::", "CALLER::", "OUTERS::", "OUTER::", "UNIT::"]
                .into_iter()
                .find_map(|prefix| {
                    let mut rest = name.as_str();
                    let mut depth = 0usize;
                    while let Some(after) = rest.strip_prefix(prefix) {
                        depth += 1;
                        rest = after;
                    }
                    (depth > 0).then_some((prefix, depth, rest))
                });
            match walked {
                Some((prefix, depth, rest))
                    if sigil.is_empty() && rest.starts_with(['$', '@', '%']) =>
                {
                    let mut unsigiled = prefix.repeat(depth);
                    unsigiled.push_str(&rest[1..]);
                    (rest[..1].to_string(), unsigiled)
                }
                _ => (sigil, name),
            }
        };
        // `::('CORE')::('&not')`: the setting's routine, which a user `sub not`
        // shadows in the stash snapshot but not in the core resolver.
        if sigil.is_empty()
            && let [head, routine] = crate::qualified::segments(Symbol::intern(&name))
            && crate::sym_in!(*head, "CORE" | "SETTING")
            && let Some(bare) = routine.as_str().strip_prefix('&')
        {
            let qualified = crate::qualified::qualified_text(*head, bare);
            let val = loan_env!(self, resolve_code_var(qualified.as_str()));
            let val = if val.is_nil() {
                Self::no_such_symbol_failure(&name)
            } else {
                val
            };
            self.stack.push(val);
            return Ok(());
        }
        if sigil.is_empty() {
            let mut parts = crate::qualified::segments(Symbol::intern(&name))
                .iter()
                .map(|part| part.as_str())
                .filter(|part| !part.is_empty());
            let val = if let Some(first) = parts.next()
                && Self::is_pseudo_package_name(first)
            {
                let mut current = self.build_pseudo_stash(Some(code), first);
                // The store holds an `our $x` under its bare name too, which
                // `OUR::("x")` does not name (#24904).
                let mut found = !matches!(
                    crate::qualified::segments(Symbol::intern(&name)),
                    [_, word] if self.names_our_scalar_only(first, word.as_str())
                );
                for part in parts {
                    let next = match current.view() {
                        // Unlike ordinary stash indexing, a symbolic name is
                        // exact: `MY::("x")` must not fall back to `$x`.
                        ValueView::Hash(symbols) => symbols.get(part).cloned(),
                        // A package member (`::('OUR')::('A')::('$x')`) is
                        // looked up in that package's stash.
                        ValueView::Package(package) => Self::stash_lookup_symbol(
                            &self.package_stash_value(package.as_str()),
                            part,
                        ),
                        _ => Self::stash_lookup_symbol(&current, part),
                    };
                    if let Some(next) = next {
                        current = next;
                    } else {
                        found = false;
                        break;
                    }
                }
                if found {
                    current
                } else {
                    Self::no_such_symbol_failure(&name)
                }
            } else {
                self.materialize_pending_for_indirect(&name);
                loan_env!(self, resolve_source_indirect_type_name(&name))
            };
            self.stack.push(val);
            return Ok(());
        }
        // `$::('OUR')::A::x` is `$OUR::A::x`: a name in the current package's
        // own stash (`A::x` at file scope, `P::A::x` inside `package P`).
        let name = match name.strip_prefix("OUR::") {
            Some(rest) if !rest.is_empty() => {
                Self::qualify_stash_name(self.our_stash_package().as_str(), rest)
            }
            _ => name,
        };
        // `@::("R::bar")` where `R` is a lexical package bound to its storage
        // name (`R\0<id>`, #17477): the variable lives under that name.
        let name = if crate::qualified::is_qualified_str(&name)
            && let Some(real) = self.resolve_package_alias_prefix(&name)
        {
            real
        } else {
            name
        };
        // For $::("x"), look up the bare name "x" (scalars are stored without sigil).
        // For @::("x"), look up "@x" (arrays are stored with sigil).
        // For %::("x"), look up "%x" (hashes are stored with sigil).
        // For &::("x"), resolve as a code variable (function lookup).
        if sigil == "&" {
            // `&CALLER::LEXICAL::("infix:<==>")` (`cmp-ok`'s operator lookup)
            // names the routine the *caller's* scope sees, an operator its
            // unit imported included; resolving the bare name here would find
            // this routine's own scope's. A name the caller's stash lacks
            // falls through to the ordinary lookup (a built-in operator).
            if let Some(at) = name.find("LEXICAL::")
                && let Some(depth) =
                    Self::caller_lexical_stash_depth(&name[..at + "LEXICAL::".len()])
            {
                let key = format!("&{}", &name[at + "LEXICAL::".len()..]);
                self.materialize_all_pending();
                if let Some(found) = self.caller_lexical_stash_entries(depth).get(&key) {
                    self.stack.push(found.clone());
                    return Ok(());
                }
            }
            // `&::($name)` is a by-name read of the function table: a routine
            // a cached unit deferred (ADR-21203) registers first, as a
            // literal `&name` does (ProcStats' `&::('extract-' ~ ...)`).
            self.materialize_pending_for_indirect(&format!("&{name}"));
            let mut val = match self.indirect_name_imported_here(code, &name) {
                Some(imported) => imported,
                None => loan_env!(self, resolve_code_var(&name)),
            };
            // An indirect name is also looked up in the package (`OUR::`), as
            // `::("x")` does in raku: an `our sub` whose declaring scope (an
            // `EVAL` unit, another thread) is gone is still a package member.
            if val.is_nil() && !crate::qualified::is_qualified_str(&name) {
                let our_name = format!("OUR::{name}");
                val = loan_env!(self, resolve_code_var(&our_name));
            }
            // A code symbol that is not there is an undefined `Failure`, not a
            // bare `Nil` — that is what lets a `//` fallback chain try the next
            // spelling (`&CALLER::LEXICAL::("infix:<$op>") // …` in `cmp-ok`)
            // while using the result directly still throws X::NoSuchSymbol.
            let val = if val.is_nil() {
                // An empty name has no sigil to report either.
                let symbol = if name.is_empty() {
                    String::new()
                } else {
                    format!("&{name}")
                };
                Self::no_such_symbol_failure(&symbol)
            } else {
                val
            };
            self.stack.push(val);
            return Ok(());
        }
        // An indirect `CALLER::`/`CALLERS::` at an immediate-block site resolves
        // lexically (the block's dynamic caller IS its lexical parent), so route
        // it through the baked scope chain exactly like the literal spellings —
        // `CALLER::` -> `OUTER::` (with the dynamic-ness check), `CALLERS::` ->
        // `OUTERS::`. Only depth 1 crosses into the lexical parent; deeper levels
        // (past the routine/closure boundary) still walk the runtime call stack.
        let caller_lexical = code
            .lex_scopes
            .get(scopes_idx as usize)
            .is_some_and(|chain| chain.caller_is_lexical());
        // Handle CALLERS:: prefix(es) — checked before CALLER:: so "CALLERS::x"
        // is not left for the CALLER:: strip (which rejects it at the `::`
        // boundary anyway, but the specific prefix reads clearer first).
        {
            let mut remaining = name.as_str();
            let mut depth = 0usize;
            while let Some(rest) = remaining.strip_prefix("CALLERS::") {
                depth += 1;
                remaining = rest;
            }
            if depth > 0 {
                let bare = sigiled_name(&sigil, remaining);
                if caller_lexical
                    && depth == 1
                    && let Some(chain) = code.lex_scopes.get(scopes_idx as usize)
                {
                    let val = match chain.resolve_outers(&bare) {
                        OuterResolution::NotDeclared => {
                            self.symbolic_name_miss(code, &sigil, &name)
                        }
                        OuterResolution::Read { depth, slot } => {
                            self.get_outer_var(code, &bare, depth, slot)
                        }
                    };
                    self.stack.push(val);
                    return Ok(());
                }
                let cascade = Compiler::callers_name_cascades(&bare);
                self.materialize_pending_code_name(&bare);
                let val = self
                    .get_callers_var(&bare, depth, cascade)
                    .unwrap_or(Value::NIL);
                self.stack.push(val);
                return Ok(());
            }
        }
        // Handle CALLER:: prefix(es) for dynamic variable lookup
        let mut remaining = name.as_str();
        let mut caller_depth = 0usize;
        while let Some(rest) = remaining.strip_prefix("CALLER::") {
            caller_depth += 1;
            remaining = rest;
        }
        if caller_depth > 0 {
            let bare = sigiled_name(&sigil, remaining);
            if caller_lexical
                && caller_depth == 1
                && let Some(chain) = code.lex_scopes.get(scopes_idx as usize)
            {
                // `$::('CALLER')::x` resolving lexically: a binding there that is
                // not dynamic is refused, as one of a routine's caller is.
                let val = match chain.resolve_outer(&bare, 1) {
                    OuterResolution::NotDeclared => self.symbolic_name_miss(code, &sigil, &name),
                    OuterResolution::Read { depth, slot } if self.is_var_dynamic(&bare) => {
                        self.get_outer_var(code, &bare, depth, slot)
                    }
                    OuterResolution::Read { .. } => {
                        return Err(crate::runtime::utils::caller_not_dynamic_error(&bare));
                    }
                };
                self.stack.push(val);
                return Ok(());
            }
            let val = self.get_caller_var(&bare, caller_depth)?;
            self.stack.push(if val.is_nil() {
                self.symbolic_name_miss(code, &sigil, &name)
            } else {
                val
            });
            return Ok(());
        }
        // OUTERS:: / OUTER:: — a lexical walk, so it is answered against the scope
        // chain the compiler saw at this site (baked in `code.lex_scopes`), NOT the
        // runtime scope stack: inside a stored closure the latter holds the CALLER's
        // blocks, which is dynamic scope and would give a different answer. This is
        // the same resolution `$OUTER::x` gets in `Compiler::emit_outer_var_access`;
        // only the moment the name becomes known differs.
        if let Some(chain) = code.lex_scopes.get(scopes_idx as usize) {
            let resolution = if let Some(rest) = Compiler::parse_outers_prefix(&name) {
                let bare = sigiled_name(&sigil, &rest);
                let res = chain.resolve_outers(&bare);
                Some((bare, res))
            } else if let Some((rest, depth)) = Compiler::parse_outer_prefix(&name) {
                let bare = sigiled_name(&sigil, &rest);
                let res = chain.resolve_outer(&bare, depth);
                Some((bare, res))
            } else if let Some(rest) = name.strip_prefix("UNIT::") {
                // UNIT:: — the compilation unit's outermost lexical scope, the
                // same lexical walk as OUTER:: but at the top of the chain.
                let bare = sigiled_name(&sigil, rest);
                let res = chain.resolve_unit(&bare);
                Some((bare, res))
            } else {
                None
            };
            if let Some((bare, res)) = resolution {
                let val = match res {
                    OuterResolution::NotDeclared => Value::NIL,
                    OuterResolution::Read { depth, slot } => {
                        self.get_outer_var(code, &bare, depth, slot)
                    }
                };
                // A scope outside this chunk answers `Nil` for a name that is
                // in none of the scopes around the code.
                let val = if val.is_nil() && !chain.declared_names().any(|n| n == bare) {
                    self.symbolic_name_miss(code, &sigil, &name)
                } else {
                    val
                };
                self.stack.push(val);
                return Ok(());
            }
        }
        let lookup_name = sigiled_name(&sigil, &name);
        let val = match self.get_env_with_main_alias(&lookup_name) {
            // `$::E::a` is a variable `$a`, not the member `a` of the enum.
            Some(val) if sigil == "$" && names_enum_member(&val, &name) => {
                self.symbolic_name_miss(code, &sigil, &name)
            }
            Some(val) => val,
            None => self.symbolic_name_miss(code, &sigil, &name),
        };
        self.stack.push(val);
        Ok(())
    }

    pub(super) fn exec_symbolic_deref_store_op(
        &mut self,
        code: &CompiledCode,
        sigil_idx: u32,
    ) -> Result<(), RuntimeError> {
        let sigil = crate::vm::vm_value_helpers::const_str(code, sigil_idx).to_string();
        let name_val = self.stack.pop().unwrap_or(Value::NIL);
        let name = name_val.to_string_value();
        // `OUR::{"X"} = v`: a key with no variable's sigil is a member of the
        // package, a type, a constant or a routine.
        if sigil == "OUR::" && !name.starts_with(['$', '@', '%']) {
            self.stack.push(name_val);
            return self.exec_index_assign_pseudo_stash_keyed_op(code, sigil_idx);
        }
        // `DYNAMIC::{'$x'} = v`: a variable of whichever caller has it.
        if sigil == "DYNAMIC::"
            && name.starts_with(['$', '@', '%'])
            && name.as_bytes().get(1) != Some(&b'*')
        {
            let value = self.stack.pop().unwrap_or(Value::NIL);
            let stored = self.store_dynamic_stash_entry(code, &name, value)?;
            self.stack.push(stored);
            return Ok(());
        }
        // `OUR::{$key} = v` and `DYNAMIC::{$key} = v`: the key carries the sigil.
        let by_symbol = !matches!(sigil.as_str(), "OUR::" | "DYNAMIC::");
        let (sigil, name) = match sigil.as_str() {
            "OUR::" | "DYNAMIC::" => {
                let scope = if sigil == "OUR::" { "OUR::" } else { "" };
                let (sigil, bare) = match name.as_bytes().first() {
                    Some(b'$' | b'@' | b'%' | b'&') => name.split_at(1),
                    _ => ("", name.as_str()),
                };
                (sigil.to_string(), format!("{scope}{bare}"))
            }
            _ => match dynamic_variable_name(&sigil, &name) {
                Some((sigil, name)) => (sigil.to_string(), name.to_string()),
                None => (sigil, name.to_string()),
            },
        };
        // Stack: [value] (already below name)
        let raw_value = self.stack.pop().unwrap_or(Value::NIL);
        let store_name = match sigil.as_str() {
            "$" => name.to_string(),
            "@" => format!("@{}", name),
            "%" => format!("%{}", name),
            // Code variables (`&::("infix:<times>")`) must be stored under the
            // `&`-sigilled name so that operator dispatch can find the closure
            // via its `&infix:<...>` env key.
            "&" => format!("&{}", name),
            _ => name.to_string(),
        };
        // `$::('OUR')::A::x = v` is `$OUR::A::x = v`: keyed in the current
        // package, as the literal spelling stores it.
        let store_name = self.our_pseudo_var_key(&store_name).unwrap_or(store_name);
        // `@::('A::x') = v` of a lexical `A` is stored as `@A::x = v` is: under
        // the name `A` is registered with.
        let store_name = match self.lexical_package_key(&store_name) {
            Some(own) => own.as_str().to_string(),
            None => store_name,
        };
        if by_symbol {
            self.refuse_symbolic_store_miss(code, &sigil, &name, &store_name)?;
        }
        // A `$` symbolic-deref store is a scalar assignment: it stores the whole
        // value (a list is held itemized), NOT just its first element.
        // `$::('x') = 1, 2` is already parsed item-assignment (RHS is `1`), so a
        // list value here is a genuine `$::('x') = (1, 2)` and must be kept whole.
        let value = if sigil == "$" {
            Self::itemize_scalar_store(&name, raw_value)
        } else if !by_symbol && name.starts_with("OUR::") && matches!(sigil.as_str(), "@" | "%") {
            // The entry an `our @a` installs is the Array itself; any other
            // entry of the stash is a Scalar.
            if let Some(existing) = self.get_env_with_main_alias(&store_name)
                && is_plain_aggregate(&existing.deref_container())
            {
                return Err(RuntimeError::new("Cannot assign to an immutable value"));
            }
            Self::itemize_scalar_store_value(raw_value)
        } else if matches!(sigil.as_str(), "@" | "%") {
            // A list assignment: into the container there is, else a new one.
            if let Some(existing) = self.get_env_with_main_alias(&store_name)
                && let Some(stored) = self
                    .store_into_aggregate_lvalue(&existing.deref_container(), raw_value.clone())?
            {
                self.stack.push(stored);
                return Ok(());
            }
            if sigil == "@" {
                crate::runtime::utils::coerce_to_array(raw_value)
            } else {
                self.coerce_object_to_hash(raw_value)?
            }
        } else {
            raw_value
        };
        // Write THROUGH an existing `ContainerRef` cell instead of overwriting
        // it with a plain value — the symbolic-deref counterpart of the
        // `SetGlobal`/`SetLocal` `ContainerRef` write-through chokepoints. A
        // plain `our $x` scalar (`OpCode::DeclareOurScalar`) installs one
        // shared cell under both its lexical name and its package-qualified
        // name; `$::('x') = v` reaches this op by the SAME (bare or
        // qualified) name, so it must land on that cell too, or the two
        // names go stale relative to each other again
        // (`t/symbolic-deref-assign-expr.t`).
        if let Some(existing) = self.env().get(&store_name).cloned()
            && let ValueView::ContainerRef(arc) = existing.view()
        {
            let value = self.coerce_container_cell_store(&arc, value)?;
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                &store_name,
                &arc,
                &value,
            );
            self.coherence.note_caller_env_write(&store_name);
            let result = if sigil == "$" {
                Self::itemize_value(value)
            } else {
                value
            };
            self.stack.push(result);
            return Ok(());
        }
        self.env_mut().insert(store_name.clone(), value.clone());
        self.update_local_if_exists(code, &store_name, &value);
        // A package-qualified symbolic store (`$::('Foo::b') = v`) must reach the
        // `our`-linked lexical alias (`$b`) immediately, like a direct
        // `$Foo::b = v`; also persist it in the package store so a later
        // bare/qualified read resolves it.
        self.set_our_var(store_name.clone(), value.clone());
        self.sync_our_local_from_qualified(code, &store_name, &value);
        // env_dirty substrate (docs/captured-outer-cell-sharing.md §10): a
        // symbolic-deref store (`$::($name) = v`) writes the target lexical by name
        // straight into env. `update_local_if_exists` refreshes the slot only when
        // it lives in *this* frame; inside a carrier (`lives-ok { $::($n) = v }`)
        // the owning slot is the carrier-caller's, reached only via the carrier
        // writeback. Log the name so `writeback_carrier_writes` reconciles it (and
        // set env_dirty) — without this the write is lost once the blanket
        // reconcile is removed (mirrors the regex `:let` path).
        self.coherence.note_caller_env_write(&store_name);
        // ...and when the target is NOT one of this frame's own locals, the owning
        // slot lives further up the stack. The compiler never saw this name (it is
        // resolved at run time), so the frame-exit writeback's compile-time filters
        // all reject it; put it on the retain-on-miss caller list instead, which
        // both refreshes the owning frame's slot and — via
        // `propagate_pending_caller_writes` — carries the value across every
        // intervening frame exit.
        if self.find_local_slot(code, &store_name).is_none() {
            self.record_runtime_name_write(&store_name);
        }
        // A `$` symbolic-deref store is a scalar assignment, so its rvalue is the
        // *itemized* container value: `flat ($::('x') = 1, 2), ...` keeps the
        // `(1,2)` as one element (matches a plain scalar assignment result).
        let result = if sigil == "$" {
            Self::itemize_value(value)
        } else {
            value
        };
        self.stack.push(result);
        Ok(())
    }

    pub(super) fn exec_indirect_type_lookup_store_op(
        &mut self,
        code: &CompiledCode,
    ) -> Result<(), RuntimeError> {
        let name_val = self.stack.pop().unwrap_or(Value::NIL);
        let name = name_val.to_string_value();
        let value = self.stack.pop().unwrap_or(Value::NIL);
        // ::('$x') stores into the variable named $x.
        // Scalars are stored without the '$' sigil, so strip it.
        // Arrays (@) and hashes (%) are stored with their sigil.
        let store_name = if let Some(bare) = name.strip_prefix('$') {
            bare.to_string()
        } else {
            name
        };
        // Write THROUGH an existing `ContainerRef` cell — see the matching
        // comment in `exec_symbolic_deref_store_op`, which this mirrors for
        // the `::('$x') = v` spelling. The running routine's captured cell
        // for the name (ADR-0024) comes first, as it does for a `$x` read
        // (#13604): the env may hold a same-named binding of the caller.
        let existing = self
            .unit_lexical_slot(&store_name, None)
            .filter(|v| v.is_container_ref())
            .or_else(|| self.env().get(&store_name).cloned());
        if let Some(existing) = existing
            && let ValueView::ContainerRef(arc) = existing.view()
        {
            let value = self.coerce_container_cell_store(&arc, value)?;
            crate::vm::vm_var_assign_ops::cell_store_preserving_container_identity(
                &store_name,
                &arc,
                &value,
            );
            self.coherence.note_caller_env_write(&store_name);
            self.stack.push(value);
            return Ok(());
        }
        self.env_mut().insert(store_name.clone(), value.clone());
        self.update_local_if_exists(code, &store_name, &value);
        // env_dirty substrate: same as exec_symbolic_deref_store_op — `::('$x') = v`
        // writes the target lexical by name, so log it for the carrier writeback,
        // and (when the owning slot is not in this frame) for the cross-frame
        // caller writeback.
        self.coherence.note_caller_env_write(&store_name);
        if self.find_local_slot(code, &store_name).is_none() {
            self.record_runtime_name_write(&store_name);
        }
        self.stack.push(value);
        Ok(())
    }

    pub(super) fn exec_assign_expr_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        dot_twigil_rmw: bool,
    ) -> Result<(), RuntimeError> {
        if code.const_sym(name_idx) == crate::symbol::wk::topic() {
            self.itemize_topic_assign_value();
        }
        // A whole array/hash assign (`@!a = (...)`) always replaces the value, so
        // there is no stale-copy hazard; pass `None` as the pre-snapshot to force
        // the mirror.
        let r = self.with_assigned_container_seeded(code, name_idx, |vm| {
            vm.exec_assign_expr_op_inner(code, name_idx, dot_twigil_rmw)
        });
        if r.is_ok() {
            self.record_foreign_dynamic_write(code, code.const_sym(name_idx));
        }
        // Phase 3 Stage 2: mirror name-based attribute writes into the shared cell.
        if r.is_ok()
            && let ValueView::Str(name) = code.constants[name_idx as usize].view()
        {
            if name.starts_with('@') || name.starts_with('%') {
                self.mirror_attr_env_to_cell(code, name_idx, None);
            } else {
                let name = name.to_string();
                self.mirror_attr_value_to_cell_by_name(code, &name);
            }
        }
        r
    }

    /// The value about to be assigned to `$_`, on the stack top, goes into the
    /// Scalar the topic holds: a `Seq` or a `List` in it is one item, so a sink
    /// context does not iterate the assignment's result and leaves the stored
    /// Seq unread (`.=split('-')`, #23559). A topic that aliases a whole container
    /// has no such Scalar.
    // Cost: O(1).
    fn itemize_topic_assign_value(&mut self) {
        if self.topic_state.topic_container_source.is_none()
            && self.stack.last().is_some_and(|value| {
                value.is_seq_value()
                    || matches!(value.view(), ValueView::Array(_, kind) if !kind.is_real_array())
            })
            && let Some(top) = self.stack.pop()
        {
            self.stack.push(Self::itemize_value(top));
        }
    }

    /// `.=` metaop on the topic `$_` (`$_ = $_.meth`). Identical to `AssignExpr`
    /// of `_` except that it (1) bypasses the read-only mark a whole-container
    /// topic (`given @a`) places on `$_` — the `.=` metaop is always allowed even
    /// where a plain `$_ = ...` throws X::Assignment::RO — and (2) for such a
    /// whole-container topic, writes the reassigned value straight through to the
    /// `@`/`%` source with container-assignment coercion (`@a = "FOO"` => `["FOO"]`),
    /// so the mutation is visible immediately inside the block.
    pub(super) fn exec_topic_dot_assign_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
    ) -> Result<(), RuntimeError> {
        // Only a whole-container topic (`given @a` / `with %h`) legitimately
        // bypasses the read-only mark: `$_` aliases a mutable `@`/`%` source and
        // the reassigned value is written straight through to it below. When the
        // topic is a genuinely immutable value (`for ^3`, `given 42`, `for 1,2,3`),
        // it is read-only with no write-through target, so `.=` must fail with the
        // usual "Cannot modify an immutable value" error rather than silently
        // bypassing the mark.
        let has_container_source = self.topic_state.topic_container_source.is_some();
        let was_ro_kind = self.lexicals.readonly_kind("_");
        let is_value = was_ro_kind.is_some()
            || self
                .env()
                .get_sym(crate::symbol::wk::topic())
                .is_some_and(Value::is_immutable_element);
        if is_value && self.topic_aggregate_dot_assign()? {
            return Ok(());
        }
        let bypass = was_ro_kind.is_some() && has_container_source;
        if was_ro_kind.is_some() && !bypass {
            return self.exec_topic_value_dot_assign();
        }
        if bypass {
            self.lexicals.unmark_readonly("_");
        }
        let r = self.exec_assign_expr_op(code, name_idx, false);
        if bypass {
            self.lexicals.restore_readonly("_", was_ro_kind);
        }
        r?;
        // Whole-container topic (`given @a`/`with %h`): `$_` aliases the container,
        // so the reassigned value is list-/hash-assigned back to the source. The
        // assignment result (the method value, e.g. `"FOO"`) is on the stack top.
        if let Some(src) = self.topic_state.topic_container_source.clone() {
            let val = self.stack.last().cloned().unwrap_or(Value::NIL);
            let written = if src.starts_with('@') {
                if matches!(val.view(), ValueView::Array(..)) {
                    val
                } else {
                    crate::runtime::utils::coerce_to_array(val)
                }
            } else if src.starts_with('%') {
                if matches!(val.view(), ValueView::Hash(_)) {
                    val
                } else {
                    crate::runtime::utils::coerce_to_hash(val)
                }
            } else {
                val
            };
            self.set_env_with_main_alias(&src, written.clone());
            self.update_local_if_exists(code, &src, &written);
            // Keep `$_` (which aliases the container) and the expression value in
            // sync with the coerced container value.
            self.set_env_with_main_alias("_", written.clone());
            self.update_local_if_exists(code, "_", &written);
            if let Some(top) = self.stack.last_mut() {
                *top = written;
            }
        }
        Ok(())
    }

    /// `%*ENV<KEY>` read by value. An element bound to a `Proxy` (`%*ENV<PATH>
    /// := Proxy.new(...)`, the shape the Env distribution exports) is FETCHed,
    /// as the general `Index` op does, so `my $copy = %*ENV<PATH>` keeps the
    /// value it read rather than the live Proxy.
    // Cost: O(1) avg (hash probe of %*ENV, falling back to the process env),
    // plus the FETCH body's own work when the element is a Proxy.
    pub(super) fn exec_get_env_index_op(
        &mut self,
        code: &CompiledCode,
        key_idx: u32,
    ) -> Result<(), RuntimeError> {
        let key = crate::vm::vm_value_helpers::const_str(code, key_idx);
        let val = if let Some(ValueView::Hash(env_hash)) =
            self.process_env_hash().as_ref().map(Value::view)
        {
            // `%*ENV` is authoritative once it exists: a key deleted from it
            // must not reappear from the process environment (#11241).
            env_hash
                .get(key)
                .cloned()
                .unwrap_or_else(|| Value::package(crate::symbol::wk::any()))
        } else if let Some(value) = std::env::var_os(key) {
            crate::runtime::builtins_collection::builtin_val(&[Value::str(
                value.to_string_lossy().to_string(),
            )])
        } else {
            Value::NIL
        };
        // A `:=`-bound element may sit in a container cell around the Proxy.
        let bound = if val.is_container_ref() {
            val.deref_container()
        } else {
            val.clone()
        };
        let val = if bound.is_proxy_value() {
            self.fetch_proxy_operand(bound)?
        } else {
            val
        };
        self.stack.push(val);
        Ok(())
    }

    pub(super) fn exec_exists_env_index_op(&mut self, code: &CompiledCode, key_idx: u32) {
        let key = crate::vm::vm_value_helpers::const_str(code, key_idx);
        let exists = if let Some(ValueView::Hash(env_hash)) =
            self.process_env_hash().as_ref().map(Value::view)
        {
            env_hash.contains_key(key)
        } else {
            std::env::var_os(key).is_some()
        };
        self.stack.push(Value::truth(exists));
    }

    pub(super) fn exec_exists_expr_op(&mut self) {
        let val = self.stack.pop().unwrap_or(Value::NIL);
        self.stack.push(Value::truth(val.truthy()));
    }

    /// `&!attr` read straight from `self`'s attributes: the fallback when a
    /// fast-path method dispatch (skip_env_setup) left no `&!attr` in env.
    /// A punned role's instance is a role-marked Mixin over the object, so it
    /// is looked through (`role P { has &.c; method m { &!c(1) } }; P.new.m`).
    // Cost: O(1) (one env read and one attribute lookup).
    pub(super) fn self_private_code_attr(&self, name: &str) -> Option<Value> {
        let attr_name = name.strip_prefix('!').filter(|n| !n.is_empty())?;
        let self_val = self.get_env_self()?;
        let object = match self_val.view() {
            // A role's own attribute lives in the Mixin-owned role cell, not in
            // the wrapped object.
            ValueView::Mixin(inner, mixins) => {
                if let Some(value) = mixins.role_attribute_by_name(attr_name) {
                    return Some(value);
                }
                Value::clone(inner.as_ref())
            }
            _ => self_val.clone(),
        };
        match object.view() {
            ValueView::Instance { attributes, .. } => attributes.as_map().get(attr_name).cloned(),
            _ => None,
        }
    }
}

/// The sigil and the name of the variable `DYNAMIC::$*x` (or `DYNAMIC::*x`
/// after a sigil) spells. `None` for a name in no `DYNAMIC::`.
// Cost: O(1).
pub(super) fn dynamic_variable_name<'n>(
    sigil: &'n str,
    name: &'n str,
) -> Option<(&'n str, &'n str)> {
    let rest = name.strip_prefix("DYNAMIC::")?;
    if !sigil.is_empty() {
        return rest.starts_with('*').then_some((sigil, rest));
    }
    rest.starts_with(['$', '@', '%']).then(|| rest.split_at(1))
}

/// The env/local key a symbolically-derefed `name` lives under. Scalars are
/// stored bare (`$::("x")` -> `x`); `@`/`%` keep their sigil.
pub(super) fn sigiled_name(sigil: &str, name: &str) -> String {
    match sigil {
        "@" | "%" => format!("{}{}", sigil, name),
        _ => name.to_string(),
    }
}

/// Whether `found`, the value of `$::(name)`, is the member of the enum that
/// `name` qualifies: a variable is in a package, not in an enum.
// Cost: O(|name|).
fn names_enum_member(found: &Value, name: &str) -> bool {
    let ValueView::Enum { enum_type, key, .. } = found.view() else {
        return false;
    };
    let segments = crate::qualified::segments(Symbol::intern(name));
    let [.., owner, member] = segments else {
        return false;
    };
    let enum_name = crate::value::user_facing_type_name(enum_type.as_str());
    *member == key && crate::qualified::segments(Symbol::intern(&enum_name)).last() == Some(owner)
}
