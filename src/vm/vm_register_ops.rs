use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;
use crate::value::ValueMap;

/// What the block that `def` is declared in captured is nearer than its class
/// or role: `env`, the variables around that, takes the block's over.
// Cost: O(b + e), b = the names of blocks that `method_code` reads, e =
// entries of the block's capture.
pub(super) fn keep_block_names(
    def: &crate::runtime::MethodDef,
    method_code: &CompiledCode,
    env: &mut crate::env::Env,
) {
    let Some(block) = &def.captured_env else {
        return;
    };
    for &name in &method_code.body_block_free {
        if let Some(own) = block.get_sym(name) {
            env.insert_sym(name, own.clone());
        }
    }
    // A constant is not among the code's free variables.
    for (&name, own) in block.iter() {
        if crate::term_names::term_spelling(name.as_str()).is_some() {
            env.insert_sym(name, own.clone());
        }
    }
}

/// Take the next unclaimed capture env recorded for `key`. Each compiled body
/// can back several `MethodDef`s (multi candidates), so the envs are consumed
/// one at a time in the order they were built.
pub(super) fn captures_pop(
    captures: &std::collections::HashMap<usize, std::cell::RefCell<Vec<Env>>>,
    key: usize,
) -> Option<Env> {
    captures.get(&key).and_then(|envs| envs.borrow_mut().pop())
}

/// Whether `code`, or a closure in it, reads the key `sym` as the name of a
/// type. The scalar `$Local` is read by the key `Local` too, by other
/// instructions.
// Cost: O(n), n = instructions of `code` and of the closures in it.
fn names_type_by(code: &CompiledCode, sym: Symbol) -> bool {
    code.ops.iter().any(|op| {
        op.type_name_const()
            .is_some_and(|name_idx| code.const_sym(name_idx) == sym)
    }) || code
        .closure_compiled_codes
        .iter()
        .any(|closure| names_type_by(closure, sym))
}

impl Interpreter {
    /// Get the current source line number from the interpreter.
    pub(crate) fn current_source_line(&self) -> Option<u32> {
        Some(self.cur_source_line as u32)
    }

    /// Get the current source file from the interpreter env.
    ///
    /// `?FILE` is a fixed key with a pre-interned symbol (`wk::file`); the
    /// by-name probe re-hashed it on every caller-frame push (#7736).
    pub(crate) fn current_source_file(&self) -> Option<String> {
        self.env()
            .get_sym(crate::symbol::wk::file())
            .and_then(|v| match v.view() {
                ValueView::Str(s) => Some(s.to_string()),
                _ => None,
            })
    }

    /// `Symbol` variant of [`Self::current_source_file`] — the file a
    /// `RoutineFrame` records as its CALL SITE.
    ///
    /// ADR-0037 Slice 1 put a `RoutineFrame` push on all four call paths, so
    /// this is now one of the hottest functions in the VM. It reads the value
    /// straight off the env ([`crate::env::Env::source_file_sym`]) instead of
    /// walking the overlay chain and interning the path, which together were
    /// ~5% of `benchmarks/bench-fib.raku`.
    ///
    /// The debug assertion re-derives the answer the slow way on every call.
    /// CI runs the whole `t/` suite on the debug binary (ADR-0014), so an
    /// `Env` mutator that forgets to maintain the field fails loudly there
    /// rather than silently mis-attributing backtrace frames in release.
    #[inline]
    pub(crate) fn current_source_file_sym(&self) -> Option<Symbol> {
        debug_assert_eq!(
            self.env().source_file_sym(),
            self.source_file_sym_by_walk(),
            "Env::file_sym diverged from a ?FILE chain walk: an Env mutator \
             changed the visible ?FILE without maintaining it"
        );
        self.env().source_file_sym()
    }

    /// [`Self::current_source_file_sym`] the slow, authoritative way: a full
    /// env-chain walk plus an intern. Only the debug assertion uses it.
    fn source_file_sym_by_walk(&self) -> Option<Symbol> {
        self.env()
            .get_sym(crate::symbol::wk::file())
            .and_then(|v| match v.view() {
                // `lookup` first so the common case interns nothing: this
                // walk runs on EVERY routine entry in a debug build and was
                // the single largest debug-only entry in the #7766 per-
                // assertion intern profile. Falling back to `intern` on a miss
                // keeps the assertion's meaning exactly: a `?FILE` string that
                // was never interned still yields a fresh symbol, which then
                // differs from `Env::source_file_sym` and fires, as before.
                ValueView::Str(s) => {
                    Some(Symbol::lookup(s.as_str()).unwrap_or_else(|| Symbol::intern(s.as_str())))
                }
                _ => None,
            })
    }

    /// Attach the defining scope to an interpolating regex literal
    /// (`OpCode::LoadRegexClosure`).
    ///
    /// Reads each listed name out of the creating frame — its local slot when
    /// the compiler baked one, otherwise `env` — and hands back a
    /// `Value::RegexCaptured` (or an adverb-bearing regex with its `captured`
    /// field filled). A name that resolves nowhere is simply left out, so the
    /// value is byte-equivalent to today's plain constant when nothing is
    /// captured. A capture that is already a shared `ContainerRef` cell is kept
    /// AS the cell, so later writes through it stay visible to the regex.
    ///
    /// A name flagged in `code.needs_cell_regex` (own, and mutated after this
    /// regex literal is constructed — see that field's doc comment) is boxed
    /// into a shared cell via `box_decl_local_cell` BEFORE being read, so the
    /// captured value IS the cell: later writes to the defining frame's local
    /// flow through it, and the stored regex observes them at match time
    /// (raku-verified same-scope mutation semantics; bug 1 of
    /// `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md`).
    /// Unmutated captures stay cheap by-value snapshots.
    ///
    /// `topic` (`Some(slot)`, or `Some(NOT_A_LOCAL)` for `env`) captures the
    /// frame's `$_` onto the value for `Regex.Bool` (`RegexClosure::topic`):
    /// a local slot by value, an env-held `$_` as its container cell.
    /// The `Pragma` name under which a regex closure's scope records its
    /// defining compunit ([`Self::regex_literal_facts_of`]).
    pub(crate) const REGEX_UNIT_KEY: &'static str = "regex-unit";

    /// The lexical package of code embedded in a regex literal. The carrier
    /// compiler reads this when the regex is matched from another package.
    // Cost: O(1).
    pub(crate) fn regex_package_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("regex-package"))
    }

    // Cost: O(1).
    pub(crate) fn regex_distribution_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("regex-distribution"))
    }

    /// Whether a routine lexically encloses a regex literal's code blocks.
    // Cost: O(1).
    pub(crate) fn regex_routine_context_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("regex-routine-context"))
    }

    /// The routines and code variables a stored regex literal holds bindings
    /// of, by name, separated by spaces: its code is compiled to call those
    /// bindings (`carrier_regex_routines`).
    // Cost: O(1).
    pub(crate) fn regex_routines_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("regex-routines"))
    }

    /// The variables that a routine around a stored regex literal declares, of
    /// those the literal holds, separated by spaces
    /// (`carrier_regex_own_names`).
    // Cost: O(1).
    pub(crate) fn regex_own_names_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("regex-own-names"))
    }

    /// The `regex_own_names_key` list of the named rule about to run, which
    /// its calls put there with the scope the rule closes over.
    // Cost: O(1).
    pub(crate) fn rule_own_names_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("rule-own-names"))
    }

    /// Add `sym` to a `regex_own_names_key` list, marked when the routine of the
    /// literal declares it (`CompiledCode::hides_held`).
    // Cost: O(n), n = the name's length.
    pub(super) fn add_regex_own_name(names: &mut String, sym: Symbol, own: bool) {
        if own {
            names.push('=');
        }
        names.push_str(sym.as_str());
        names.push(' ');
    }

    /// Add the routine bound as `amp` (`&name`) to a `regex_routines_key` list.
    // Cost: O(n), n = `amp`'s length.
    pub(super) fn add_regex_routine(routines: &mut String, amp: &str) {
        if !routines.is_empty() {
            routines.push(' ');
        }
        routines.push_str(amp.trim_start_matches('&'));
    }

    /// The invocation that owns a stored regex literal's non-local returns.
    // Cost: O(1).
    pub(crate) fn regex_return_target_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("regex-return-target"))
    }

    /// Which activation of that routine it is (`ExitTarget::invocation`).
    // Cost: O(1).
    pub(crate) fn regex_return_invocation_key() -> Symbol {
        static KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
        *KEY.get_or_init(|| crate::meta_ns::MetaNs::Pragma.key_for_str("regex-return-invocation"))
    }

    pub(super) fn capture_regex_closure(
        &mut self,
        code: &CompiledCode,
        base: &Value,
        topic: Option<u32>,
        captures: &[(Symbol, u32)],
        facts: crate::opcode::RegexLiteralFacts,
    ) -> Value {
        let mut scope: ValueMap = ValueMap::default();
        let mut routines = String::new();
        let mut own_names = String::new();
        // An `EVAL` unit runs in the frame of the sub around it.
        let in_routine = code.has_variables_of_its_own() || self.in_eval_unit_code();
        // A block, or the code of another regex, has variables of its own too.
        // TODO: only their terms are told from the package's so far.
        let in_block = code.is_pointy_block || self.regex_state.in_regex_code_block;
        let mut held = crate::runtime::regex::regex_held_rules::HeldRules::new();
        for (sym, slot) in captures {
            let name = sym.resolve();
            if *slot == crate::opcode::LEXSUB_BINDING {
                if let Some(v) = self.regex_lexsub_binding(code, *sym) {
                    Self::add_regex_routine(&mut routines, &name);
                    let mut held_scope = Vec::new();
                    let rule = Symbol::intern(name.trim_start_matches('&'));
                    Self::hold_rule_binding(rule, &v, &mut held, &mut held_scope);
                    scope.extend(held_scope);
                    scope.insert(name.to_string(), v);
                }
                continue;
            }
            if *slot == crate::opcode::PACKAGE_SUB_BINDING {
                if let Some(routine) = self.routine_past_variable(&name[1..]) {
                    Self::add_regex_routine(&mut routines, &name);
                    scope.insert(name.to_string(), routine);
                }
                continue;
            }
            let store_only = *slot == crate::opcode::OUTER_STORE_ONLY;
            let is_local = *slot != crate::opcode::NOT_A_LOCAL && !store_only;
            if is_local && code.needs_cell_regex.contains(sym) {
                self.box_decl_local_cell(code, *slot as usize);
            }
            let from_local = is_local
                .then(|| self.locals.get(*slot as usize))
                .flatten()
                .filter(|v| !v.is_nil())
                .cloned();
            // A name with no local slot resolves exactly as a bare `GetGlobal`
            // read of it would: an escaped `our sub`'s persisted block lexical,
            // a package-block `my` and a file-scope `my` of the running
            // routine's own compunit are authoritative over `env`, which does
            // not hold them once the declaring block (or module load) is done.
            let Some(v) = from_local
                // A term is the one the running routine captured, not that of
                // a block which calls the routine.
                .or_else(|| {
                    name.starts_with(crate::term_names::TERM_PREFIX)
                        .then(|| self.captured_variable(*sym))?
                })
                .or_else(|| {
                    self.escaping_our_read(name.as_str())
                        .filter(|v| !v.is_nil())
                })
                // A free name the closure captured as an upvalue (an outer
                // `our $x` a method's regex reads): its binding, as
                // `GetUpvalue` reads it (`compute_upvalues`).
                .or_else(|| {
                    if is_local || store_only {
                        return None;
                    }
                    let index = code.upvalue_syms.iter().position(|s| s == sym)?;
                    match self.upvalues.get(index) {
                        Some(Some(v)) => Some(v.clone()),
                        // No upvalue array (a method body): by name, as
                        // `exec_get_upvalue_op` falls back.
                        _ => self
                            .get_env_with_main_alias_sym(name.as_str(), *sym)
                            .or_else(|| self.package_chain_var_fallback(*sym)),
                    }
                })
                .or_else(|| self.package_scope_lexical_in(code, name.as_str()))
                .or_else(|| self.unit_scope_lexical(name.as_str(), None))
                // A kebab-case name this chunk captured from an enclosing frame
                // (it is one of the closure's free variables) is read from the
                // closure's env like a short name: the creating frame holds the
                // enclosing binding, which nothing rebinds under the match.
                .or_else(|| {
                    (!store_only || code.free_var_syms.contains(sym))
                        .then(|| self.env().get(name.as_str()).cloned())?
                })
            else {
                continue;
            };
            if v.is_nil() {
                continue;
            }
            // An enum of a package around the literal is nearer than a term
            // which no routine or block inside that package binds.
            let is_term = name.starts_with(crate::term_names::TERM_PREFIX);
            let binds = is_local || code.is_routine_scoped_free(*sym);
            let v = (!binds)
                .then(|| self.enum_key_around_code(*sym))
                .flatten()
                .unwrap_or(v);
            // Its code may write it beside a read-only variable of the name.
            if facts.has_code {
                self.decide_captured_cell(&name, &v);
            }
            if name.starts_with('&') {
                Self::add_regex_routine(&mut routines, &name);
            }
            if (!name.starts_with('&') || is_local && code.my_declared_sym.contains(sym))
                && facts.has_code
                && (is_local && (in_routine || is_term && in_block)
                    || code.is_routine_scoped_free(*sym))
            {
                let own = is_local || code.hides_held.contains(sym);
                Self::add_regex_own_name(&mut own_names, *sym, own);
            }
            scope.insert(name.to_string(), v);
        }
        // `use MONKEY-SEE-NO-EVAL` is lexical: a regex that closes over names
        // and interpolates a string carrying code blocks (`<{$re}>`) keeps the
        // pragma of the scope it was written in, whoever matches it later.
        // The pattern test first: `monkey_see_no_eval` is a pragma lookup, and
        // this runs on every evaluation of a regex literal.
        if facts.has_eval_block && self.monkey_see_no_eval() {
            // The interpolated string is compiled in the regex's own lexical
            // scope, so its code blocks may name any lexical visible there
            // (`<{$re}>` with `$re ~ ' { $obj.note($/) }'`): capture the
            // defining frame's set locals too, not only the names the literal
            // spells.
            for (slot, name) in code.locals.iter().enumerate() {
                if scope.contains_key(name.as_str()) {
                    continue;
                }
                if let Some(v) = self.locals.get(slot).filter(|v| !v.is_nil()) {
                    scope.insert(name.to_string(), v.clone());
                }
            }
        }
        if !scope.is_empty() && self.monkey_see_no_eval() {
            scope.insert(
                crate::meta_ns::MetaNs::Pragma
                    .key_for_str("MONKEY-SEE-NO-EVAL")
                    .as_str()
                    .to_string(),
                Value::TRUE,
            );
        }
        // The code of a regex literal (`$(f())`, `{ f() }`, `<{ f() }>`) runs
        // wherever the regex is matched, but the routines it names are those
        // of the compunit it was written in: carry that unit along (#16512).
        if facts.has_code {
            let package = code.package.unwrap_or(self.current_package_sym());
            scope.insert(
                crate::meta_ns::MetaNs::Pragma
                    .key_for_str(Self::REGEX_UNIT_KEY)
                    .as_str()
                    .to_string(),
                Value::str(self.current_unit.resolve().to_string()),
            );
            scope.insert(
                Self::regex_package_key().resolve(),
                Value::str(package.resolve()),
            );
            scope.insert(
                Self::regex_distribution_key().resolve(),
                self.module
                    .resolve_package_distribution(package.as_str())
                    .unwrap_or(Value::NIL),
            );
            // Always present, so that a regex matched by another's code does
            // not read the routines of that one.
            scope.insert(Self::regex_routines_key().resolve(), Value::str(routines));
            scope.insert(Self::regex_own_names_key().resolve(), Value::str(own_names));
            scope.insert(
                Self::regex_routine_context_key().resolve(),
                Value::truth(code.lexically_in_routine || code.is_routine),
            );
            if (code.lexically_in_routine || code.is_routine)
                && let Some(target) = self.catch_handler_return_target()
            {
                scope.insert(
                    Self::regex_return_target_key().resolve(),
                    Value::int(target.routine as i64),
                );
                scope.insert(
                    Self::regex_return_invocation_key().resolve(),
                    Value::int(target.invocation as i64),
                );
            }
        }
        if facts.names_package_rule {
            self.capture_regex_types(base, &mut scope);
        }
        // The defining frame's `$_` (see `RegexClosure::topic`): a set local
        // slot by value, otherwise the env `$_`'s container cell.
        let topic = topic.and_then(|slot| {
            (slot != crate::opcode::NOT_A_LOCAL)
                .then(|| self.locals.get(slot as usize))
                .flatten()
                .filter(|v| !v.is_nil())
                .cloned()
                .or_else(|| Some(self.topic_container_cell()))
        });
        if scope.is_empty() && topic.is_none() {
            return base.fresh_regex_code_object();
        }
        // The calls of a scope's `my regex` are bound to that very rule; the
        // regex still shows as it was written.
        let bound = match base.view() {
            ValueView::Regex(p) => {
                crate::runtime::regex::regex_held_rules::bind_held_rules(&p, &held).inspect(|_| {
                    let written = Value::regex_written_pattern_key().resolve();
                    scope.insert(written, Value::str(p.to_string()));
                })
            }
            ValueView::RegexWithAdverbs(a) => {
                crate::runtime::regex::regex_held_rules::bind_held_rules(&a.pattern, &held)
            }
            _ => None,
        };
        let bound = bound.map(std::sync::Arc::new);
        let scope = (!scope.is_empty()).then(|| std::sync::Arc::new(scope));
        let topic_only = scope.is_none();
        match base.view() {
            ValueView::Regex(p) => {
                let rebound = bound.is_some();
                let closure = Value::regex_closure(
                    bound.unwrap_or_else(|| std::sync::Arc::clone(&p)),
                    scope,
                    // An anonymous declarator term's signature rides on the value;
                    // attaching the defining scope must not drop it.
                    base.regex_signature(),
                    // A topic-only capture changes nothing about the pattern, so
                    // its source tree survives whole. So does the tree of a
                    // pattern that interpolates no name: its code blocks are
                    // the ones the phaser lift rewrote (#10550), and the
                    // pattern text still spells the phasers it took out.
                    base.regex_source_tree_arc().filter(|tree| {
                        !rebound
                            && (topic_only
                                || tree.contains_array_interpolation()
                                || tree.contains_regex_value_interpolation()
                                || tree.interpolation_names().is_empty())
                    }),
                    topic,
                    base.regex_declared_source_arc(),
                );
                // A `set_name` given to the literal's code object survives
                // attaching the defining scope.
                if let Some(name) = base.regex_name() {
                    closure.set_regex_name(name);
                }
                closure
            }
            ValueView::RegexWithAdverbs(a) => {
                let mut adv = a.clone();
                if let Some(bound) = bound {
                    let written = std::mem::replace(&mut adv.pattern, bound);
                    adv.display_pattern
                        .get_or_insert_with(|| std::sync::Arc::from(written.as_str()));
                }
                adv.captured = scope;
                adv.topic = topic;
                Value::regex_with_adverbs(adv)
            }
            _ => base.clone(),
        }
    }

    // Cost: O(f * d + n + l), the closure-capture cost (see `capture_closure_env`), f = free
    // vars, d = creating chain depth, n = entries of its narrow top tiers, l = shared layers.
    pub(super) fn exec_make_gather_op(
        &mut self,
        code: &CompiledCode,
        body: u32,
        mode: crate::opcode::GatherMode,
    ) -> Result<(), RuntimeError> {
        // Box captured-and-mutated lexicals the gather body reads into shared
        // ContainerRef cells BEFORE snapshotting the env: the body pulls
        // lazily after this frame moves on, so a by-value copy would miss
        // later writes (`my $x = 1; my $s = gather { take $x }; $x = 2` must
        // take 2). The boxing rules are exactly the closure-capture ones.
        let body_code = resolve_closure_code(code, Some(body));
        self.box_captured_lexicals(code, &body_code);
        // The body sees exactly what a closure literal in its place would:
        // its free variables plus the system names, filtered out of the
        // env tiers (`capture_closure_env`). Cloning the whole env instead
        // copied the creating scope's overlay on the first insert below,
        // O(every name in scope) per `gather` evaluation (#9170).
        let mut env = self.capture_closure_env(code, &body_code);
        // The variable of the package body that the running routine is declared
        // in, where the env shows the caller's of the name.
        if let Some(cc) = &body_code {
            for (i, sym) in cc.free_var_syms.iter().enumerate() {
                if (code.local_slots_of(*sym).is_empty()
                    || (matches!(cc.free_var_parent_slots.get(i), Some(None))
                        && !cc.captures_own_declaration.contains(sym)))
                    && let Some(own) = self
                        .package_body_routine_read(code, sym.as_str())
                        .or_else(|| self.our_variable_for_capture(code, *sym))
                {
                    env.insert_sym(*sym, own);
                }
            }
        }
        if let Some(cc) = &body_code
            && !cc.lexsub_refs.is_empty()
        {
            let mut upvalues = self.capture_upvalues(code, &body_code);
            for (sym, val) in self.bind_lexsub_upvalues(code, cc, &mut upvalues) {
                env.insert_sym(sym, val);
            }
        }
        // A file-scope `our` variable is reachable by its bare name only
        // through the env that declared it, and the capture above keeps
        // just the body's own free variables: a routine the body calls
        // (`sub f { $a }`, `our $a` at file scope) would read `Any`. Hand
        // the shared containers over, unless the capture already holds
        // that name (a nearer lexical of the same spelling).
        // Constants (`\C`) are not handed over: a routine reads a term
        // through the constant tables.
        // Cost: O(g), g = file-scope `our` variables declared so far, not
        // counting constants.
        let our_vars = self.lexicals.our_vars.snapshot();
        for sym in our_vars.gather_handover_names().iter() {
            if env.contains_key_sym(*sym) {
                continue;
            }
            if let Some(v) = self.get_our_var(sym.as_str()) {
                env.insert_sym(*sym, v);
            }
        }
        env.insert("__mutsu_lazylist_from_gather".to_string(), Value::TRUE);
        // A `samewith` in the body redispatches the routine the gather was
        // WRITTEN in, but the body runs after that routine has returned and
        // its dynamic dispatch frame has been popped. Capture the context
        // with the env snapshot so it survives (Digest::SHA3's `Keccak`
        // ends in `gather for samewith $inputBytes, ...`).
        self.dispatch.capture_samewith_context_into(&mut env);
        // A forward aggregate free var with no baked parent slot is the
        // self-reference in a binding initializer (`my @a := gather {
        // ... @a ... }`). Tag it before the LazyList is built; GetArrayVar
        // then exposes the live take collector while this gather is being
        // forced, instead of reading the pre-declaration Any snapshot.
        if let Some(analysis) = &body_code {
            for (i, sym) in analysis.free_var_syms.iter().enumerate() {
                let has_baked_slot = analysis
                    .free_var_parent_slots
                    .get(i)
                    .copied()
                    .flatten()
                    .is_some();
                let is_forward_aggregate = !has_baked_slot
                    && sym.with_str(|name| name.starts_with('@') || name.starts_with('%'))
                    && !code.local_slots_of(*sym).is_empty();
                if is_forward_aggregate {
                    sym.with_str(|name| {
                        env.insert(MetaNs::GatherSelfRef.owned_key_for_str(name), Value::TRUE);
                    });
                }
            }
        }
        // Record the compunit the `gather` is written in: pulled later by a
        // caller of another unit, its body must still see what this one imports.
        let mut list = LazyList {
            fixtures: self.capture_fixtures(),
            // Where the body was written; every pull restores it
            // (`enter_gather_scope`, `enter_gather_defining_unit`).
            origin: Some(crate::value::GatherOrigin {
                unit: self.current_unit,
                defining_unit: self.executing_unit_sym(),
                package: self.current_package_sym(),
                loop_values: mode != crate::opcode::GatherMode::Seq,
                readonly: body_code
                    .as_ref()
                    .and_then(|cc| self.lexicals.capture_readonly_state(cc)),
            }),
            env,
            cache: std::sync::Mutex::new(None),
            generation_state: std::sync::Mutex::new(None),
            compiled_fns: body_code
                .as_ref()
                .map(|cc| cc.compiled_fns.clone().unwrap_or_default()),
            compiled_code: body_code,
            elems_count: None,
            scan_spec: None,
            sequence_spec: None,
            coroutine: Some(std::sync::Mutex::new(crate::value::GatherCoroutineState {
                ip: 0,
                locals: Vec::new(),
                stack: Vec::new(),
                inline_given_scopes: Vec::new(),
                env: crate::env::Env::new(),
                finished: false,
                started: false,
                for_loop_resume: None,
                state_scope_id: crate::value::next_instance_id(),
                running_collector: None,
                parked_calls: Vec::new(),
                registries: Vec::new(),
                loop_scopes: Vec::new(),
                let_saves: Vec::new(),
                own_dynamics: Vec::new(),
                dies_with: None,
            })),
            lazy_pipe: None,
            closure_seq: None,
            walk_pending: None,
            cat_pull: None,
            list_context: false,
            hyper_kind: Default::default(),
            hyper_config: None,
            cached_no_sink: false,
            generator_origin: None,
            exhausted: Default::default(),
            producer: Default::default(),
            iterator_use: Default::default(),
            itemized: false,
        };
        if mode == crate::opcode::GatherMode::EndlessLoop {
            list.mark_lazy();
        }
        let list = Value::lazy_list(crate::gc::Gc::new(list));
        let val = match mode {
            // A plain gather is a `Seq` whose body pulls from the
            // coroutine list (ADR-11678 §2.1); the list stays private to it.
            crate::opcode::GatherMode::Seq | crate::opcode::GatherMode::Loop => {
                Value::seq_deferred(crate::value::SeqSource::Gather(list))
            }
            crate::opcode::GatherMode::EndlessLoop | crate::opcode::GatherMode::LazyLoop => list,
        };
        self.stack.push(val);
        Ok(())
    }

    /// Resolve the creating frame's local slot for a captured free var / upvalue
    /// (`parent_slots[i]` parallel to the sym list, baked at the closure's emit
    /// point by `Compiler::add_closure_code_baked`). With `MUTSU_SHADOW_SLOTS`
    /// active the baked slot wins — a name can occupy several creator slots and
    /// the `rposition` name search always picks the innermost shadow, which is
    /// wrong for a closure created outside that shadow's block. Gated: with the
    /// gate off (default / CI) this is byte-identical to the pre-campaign
    /// `rposition` search. The baked slot is validated against the slot's name
    /// (stale/hand-built chunks fall back to the search). §1.3 closure-capture
    /// slot bake.
    pub(super) fn resolve_capture_slot(
        &self,
        code: &CompiledCode,
        parent_slots: &[Option<u32>],
        own_declaration: &[crate::symbol::Symbol],
        i: usize,
        sym: crate::symbol::Symbol,
    ) -> Option<usize> {
        if crate::compiler::shadow_slots_active()
            && let Some(baked) = parent_slots.get(i).copied().flatten()
            && let Some(name) = code.locals.get(baked as usize)
            && sym.with_str(|s| name == s)
        {
            return Some(baked as usize);
        }
        // A name the running frame binds as a `for` loop PARAMETER is the
        // loop's own per-iteration binding, never a slot to capture from this
        // frame (`CompiledCode::for_loop_param_syms`). The name search below
        // does not know where in the frame a slot was declared, so a
        // same-named `my` appearing LATER in the same compilation unit -- a
        // sibling block's `my $v`, which is a different lexical entirely --
        // was found and captured instead of the loop's binding, and the
        // closure read `Nil`:
        //
        //     { my @a = 10, 20; my @c;
        //       for @a -> $v is rw { @c.push(-> { $v = $v + 1 }) }
        //       @c[0](); @c[1](); say @a }    # [10 20], raku says [11 21]
        //     { my $v = 1; say $v }           # <- adding this broke the above
        //
        // The emit-time bake is what supplies the missing position: it is the
        // creating frame's `local_map` AT THE CLOSURE'S CREATION POINT, so a
        // baked `None` means the frame had no such local *then*. Combined with
        // the loop-parameter test that is precise -- a genuine capture of a
        // `my` declared before the closure bakes `Some(slot)` and is
        // unaffected.
        if matches!(parent_slots.get(i), Some(None)) && code.for_loop_param_syms.contains(&sym) {
            return None;
        }
        // The last slot of that name (the innermost shadow), through the
        // chunk's name index rather than a scan of every local (#9170).
        let slot = code.local_slots_of(sym).last().map(|&slot| slot as usize)?;
        // A sigilless binding (a term key, `\\x`) the frame had no slot for at
        // the creation point is another binding -- a later block's `my \\x`,
        // whose unset slot read as `Nil` (#18176) -- unless the closure is
        // the initializer of that very declaration (`my \\S := gather {
        // S.iterator ... }`, `captures_own_declaration`) or the slot is
        // already a shared cell.
        if matches!(parent_slots.get(i), Some(None))
            && !own_declaration.contains(&sym)
            && !self.locals.get(slot).is_some_and(Value::is_container_ref)
        {
            return None;
        }
        Some(slot)
    }

    /// Overwrite `env`'s entry for each free variable of `callee` that the
    /// CURRENTLY RUNNING frame (`code`) owns as a local slot, with the live
    /// slot value.
    ///
    /// This is the by-name half of [`Self::capture_closure_env`]'s "upvalue
    /// read" step, factored out for the one env-capture site that cannot use
    /// that function: a *named* sub returned as the trailing value of its
    /// declaring routine (`sub outer { my $a = 2; sub inner {...} }`). That path
    /// flattens the frame's env with `clone_env()`, but a `my` in a routine body
    /// lives in the frame's local SLOT and is not necessarily mirrored into
    /// `env` — so the flattened snapshot either lacks the name entirely or, when
    /// an enclosing scope declared the same name, still holds the OUTER
    /// binding's value. Either way the escaping Sub then resolved the name
    /// against its caller instead of its declaration scope: lexical scoping
    /// degrading into dynamic scoping.
    /// Returns the names it installed, so the caller can vouch for them as
    /// `SubData::authoritative_captures`: the declaring frame is gone by the
    /// time such a Sub is called, so its snapshot can never be stale, and the
    /// call-time merge must install it with OVERWRITE rather than losing to a
    /// same-named lexical in whatever frame invokes it.
    pub(crate) fn inject_frame_locals_for_free_vars(
        &self,
        code: &CompiledCode,
        callee: &CompiledCode,
        env: &mut Env,
    ) -> Vec<crate::symbol::Symbol> {
        let mut installed = Vec::new();
        for (i, sym) in callee.free_var_syms.iter().enumerate() {
            // Dynamics (`$*x`), the topic, attribute twigils and `__mutsu_*`
            // metadata resolve through their own stores against the LIVE frame
            // by design — never freeze one into a lexical snapshot.
            if !sym.is_plain_user_lexical() {
                continue;
            }
            if let Some(slot) = self.resolve_capture_slot(
                code,
                &callee.free_var_parent_slots,
                &callee.captures_own_declaration,
                i,
                *sym,
            ) && let Some(val) = self.locals.get(slot)
            {
                env.insert_sym(*sym, val.clone());
                installed.push(*sym);
            }
        }
        installed
    }

    /// The `slots` around a class that no variable of its body hides. The body
    /// of a class the parse composed was split: its plan has no variables, and
    /// `slots` may name one that the body declares too. `inline_lexicals` are
    /// variables of the body that live in slots of this frame.
    // Cost: O(s * (r + i)), s = `slots`, r = what `package_binds` costs, i =
    // `inline_lexicals`.
    pub(super) fn slots_around_class_body(
        &self,
        class: &str,
        slots: &[(Symbol, u32)],
        inline_lexicals: &[Symbol],
    ) -> Vec<(Symbol, u32)> {
        slots
            .iter()
            .copied()
            .filter(|(name, _)| {
                inline_lexicals.contains(name) || !self.package_binds(Some(class), name.as_str())
            })
            .collect()
    }

    /// Snapshot the lexical variables a class method closes over at its
    /// declaration site.  Class registration stores a `MethodDef`, rather than
    /// a `SubData`, so it does not otherwise go through `capture_closure_env`.
    /// In particular, a `my` declared in a routine body can exist only in that
    /// frame's local-slot store when the class is registered. Returns whether
    /// any method's capture was replaced.
    pub(crate) fn capture_declared_method_envs(
        &mut self,
        code: &CompiledCode,
        class: &str,
        outer_lexical_slots: &[(Symbol, u32)],
    ) -> bool {
        let method_codes: Vec<(std::sync::Arc<CompiledCode>, Vec<Symbol>)> = {
            let registry = self.types.registry();
            registry
                .owner_method_names(class)
                .into_iter()
                .flat_map(|name| {
                    registry
                        .user_method_overloads(class, name.as_str())
                        .into_iter()
                        .flatten()
                        .filter_map(|def| {
                            (def.role_origin.is_none())
                                .then(|| def.compiled_code.clone())
                                .flatten()
                                .map(|code| (code, decl_time_signature_reads(&def.param_defs)))
                        })
                })
                .collect()
        };
        let captures =
            self.declared_method_capture_envs(code, class, method_codes, outer_lexical_slots, &[]);
        if captures.is_empty() {
            return false;
        }
        let owner = crate::symbol::Symbol::intern(class);
        // ADR-17639 D1: a kept class's methods hold their capture in a site
        // cell, which every cached clone of the definition shares. A re-entry
        // writes the cells and rewrites no `MethodDef`, so no method cache is
        // flushed.
        if self.write_declared_capture_cells(owner, &captures) {
            return false;
        }
        self.types
            .registry_mut()
            .map_user_methods_in_place(owner, |def| {
                let Some(method_code) = &def.compiled_code else {
                    return;
                };
                // A method a closure installed through the MOP
                // (`^add_multi_method`, `^add_method`) already carries the
                // environment of the closure itself; the class declaration
                // frame's capture is not its scope (it lacks the `$attr` /
                // `$name` the closure read from its creator). A capture this
                // pass made itself (marker 1) is replaced: a kept lexical class
                // re-captures on every entry of its declaring routine (#16978).
                if def.captured_env.as_ref().is_some_and(|env| {
                    env.get("__mutsu_declared_method_capture")
                        .is_some_and(|marker| marker.as_int() != Some(1))
                }) {
                    return;
                }
                let key = std::sync::Arc::as_ptr(method_code) as usize;
                if let Some(mut env) = captures_pop(&captures, key) {
                    keep_block_names(def, method_code, &mut env);
                    // A method hoisted out of a nested block also takes that
                    // block's capture into `captured_env` later
                    // (`exec_capture_nested_method_env_op`), so it keeps the
                    // rewrite path rather than a cell.
                    def.capture_cell = def.nested_capture_index.is_none().then(|| {
                        std::sync::Arc::new(crate::runtime::SiteCaptureCell::new(env.clone()))
                    });
                    def.captured_env = Some(env);
                }
            });
        true
    }

    /// The role analogue of [`Self::capture_declared_method_envs`]. A role
    /// declared in a routine body has the same problem — its methods' `my`
    /// captures live only in the declaring frame's local slots — and its
    /// methods are stored on the `RoleDef`, not in the class method table, so
    /// the class-side pass never sees them (it skips `role_origin.is_some()`
    /// methods on purpose: a composed copy closes over the ROLE's declaration
    /// site, not the composing class's). Setting the capture here means the
    /// `md.clone()` in `compose_role_into_class` carries it into every
    /// composing class for free.
    pub(crate) fn capture_declared_role_method_envs(
        &mut self,
        code: &CompiledCode,
        role: &str,
        outer_lexical_slots: &[(Symbol, u32)],
        type_param_defs: &[crate::ast::ParamDef],
        only_role_id: Option<u64>,
    ) {
        // A role's TYPE PARAMETERS are bound per composition, not captured:
        // `my role R[Str:D $s] { method tag { $s } }` reads `$s` from the
        // binding `does R["x"]` makes. mutsu allocates one local slot per name
        // for the whole chunk, so an unrelated earlier `my $s` in the same file
        // is in `outer_lexical_slots` and would be captured over the parameter
        // (`t/positional-read-of-a-non-positional.t`: `C.tag` read `(Any)`).
        let outer_lexical_slots: Vec<(Symbol, u32)> = outer_lexical_slots
            .iter()
            .filter(|(sym, _)| {
                !type_param_defs.iter().any(|pd| {
                    let bare = pd.name.trim_start_matches(|c: char| "$@%&".contains(c));
                    sym.with_str(|s| s == bare || s == pd.name.as_str() || s == pd.storage_name())
                })
            })
            .copied()
            .collect();
        // No early return on an empty slot list: a method may still name a
        // lexical type of an enclosing scope (#13014), or the role's own
        // lexical name.
        let outer_lexical_slots = &outer_lexical_slots[..];
        let (body_scalars, method_codes) = {
            let registry = self.types.registry();
            let Some(role_def) = registry
                .roles
                .get(role)
                .filter(|def| only_role_id.is_none_or(|role_id| def.role_id == role_id))
                .map(|def| &**def)
                .or_else(|| {
                    registry
                        .role_candidates
                        .get(role)?
                        .iter()
                        .find(|candidate| {
                            only_role_id
                                .is_some_and(|role_id| candidate.role_def.role_id == role_id)
                        })
                        .map(|candidate| &candidate.role_def)
                })
            else {
                return;
            };
            let body_scalars: Vec<Symbol> = role_def
                .deferred_body
                .iter()
                .flat_map(|op| crate::ast::scope_members(std::slice::from_ref(&op.raw)))
                .filter_map(|stmt| match stmt {
                    Stmt::VarDecl { name, .. } if !name.starts_with(['@', '%', '&']) => {
                        Some(Symbol::intern(name.trim_start_matches('$')))
                    }
                    _ => None,
                })
                .collect();
            let method_codes: Vec<(std::sync::Arc<CompiledCode>, Vec<Symbol>)> = role_def
                .methods
                .values()
                .flatten()
                // Skip a method this role COMPOSED from another role
                // (`role B does A[...] { }`): it closes over `A`'s declaration
                // site, and `A` recorded that capture itself. Capturing it again
                // here would bind `B`'s enclosing lexicals over `A`'s parameters
                // — `role A [:$a = 1, :$b = $a * 2]` composed into `B` read a
                // file-scope `my $a = 0` (roast S14-roles/parameterized-mixin.t).
                // The class-side pass skips `role_origin.is_some()` for the same
                // reason.
                .filter(|def| def.role_origin.is_none())
                .filter_map(|def| {
                    def.compiled_code
                        .clone()
                        .map(|code| (code, decl_time_signature_reads(&def.param_defs)))
                })
                .collect();
            (body_scalars, method_codes)
        };
        let captures = self.declared_method_capture_envs(
            code,
            role,
            method_codes,
            outer_lexical_slots,
            &body_scalars,
        );
        if captures.is_empty() {
            return;
        }
        // Every `RoleDef` copy gets its OWN cursor over the recorded envs: the
        // registry's `roles` entry and each parameterized candidate hold
        // independent clones of the same methods, and composition may read
        // either, so both must end up carrying the capture.
        let apply = |role_def: &mut crate::runtime::RoleDef| {
            let cursor: std::collections::HashMap<usize, std::cell::RefCell<Vec<Env>>> = captures
                .iter()
                .map(|(k, v)| (*k, std::cell::RefCell::new(v.borrow().clone())))
                .collect();
            for defs in role_def.methods.values_mut() {
                for def in defs.iter_mut() {
                    let Some(method_code) = &def.compiled_code else {
                        continue;
                    };
                    let key = std::sync::Arc::as_ptr(method_code) as usize;
                    if let Some(mut env) = captures_pop(&cursor, key) {
                        keep_block_names(def, method_code, &mut env);
                        def.captured_env = Some(env);
                    }
                }
            }
        };
        let mut registry = self.types.registry_mut();
        if let Some(role_def) = registry.roles.get_mut(role)
            && only_role_id.is_none_or(|role_id| role_def.role_id == role_id)
        {
            apply(role_def);
        }
        if let Some(candidates) = registry.role_candidates.get_mut(role) {
            for candidate in candidates.iter_mut() {
                if only_role_id.is_none_or(|role_id| candidate.role_def.role_id == role_id) {
                    apply(&mut candidate.role_def);
                }
            }
        }
    }

    /// Record on the registered role (and each of its parameterized
    /// candidates) the cells `exec_register_role_op` boxed for the body's `:=`
    /// sources, so every composition runs the body against the declaration
    /// site's variables (`RoleDef::body_bind_cells`, #11087).
    // Cost: O(b + k), b = the body's bind sources, k = the role's candidates.
    pub(crate) fn record_role_body_bind_cells(
        &mut self,
        code: &CompiledCode,
        role: &str,
        body_bind_source_slots: &[u32],
    ) {
        let cells: Vec<(Symbol, Value)> = body_bind_source_slots
            .iter()
            .filter_map(|slot| {
                let slot = *slot as usize;
                let cell = self.locals.get(slot)?;
                cell.is_container_ref()
                    .then(|| (Symbol::intern(&code.locals[slot]), cell.clone()))
            })
            .collect();
        if cells.is_empty() {
            return;
        }
        let mut registry = self.types.registry_mut();
        if let Some(role_def) = registry.roles.get_mut(role) {
            role_def.body_bind_cells = cells.clone();
        }
        if let Some(candidates) = registry.role_candidates.get_mut(role) {
            for candidate in candidates.iter_mut() {
                candidate.role_def.body_bind_cells = cells.clone();
            }
        }
    }

    /// Shared core of the class and role passes: for each compiled method body,
    /// build the `Env` of the declaring frame's lexicals it actually closes
    /// over, keyed by the body's `CompiledCode` identity. `body_scalars` are the
    /// scalars the package body itself declares: a read of one is no read of an
    /// outer type of that spelling.
    // Cost: O(m * f * (b + s)), m = methods, f = the free names of one,
    // b = `body_scalars`, s = the declaring frame's slots.
    fn declared_method_capture_envs(
        &mut self,
        code: &CompiledCode,
        owner: &str,
        method_codes: Vec<(std::sync::Arc<CompiledCode>, Vec<Symbol>)>,
        outer_lexical_slots: &[(Symbol, u32)],
        body_scalars: &[Symbol],
    ) -> std::collections::HashMap<usize, std::cell::RefCell<Vec<Env>>> {
        let lexical_type_aliases: Vec<Symbol> = owner
            .split_once('\u{0}')
            .map(|(qualified, _)| {
                let qualified = Symbol::intern(qualified);
                let short = crate::qualified::unqualified_part(qualified);
                if short == qualified {
                    vec![qualified]
                } else {
                    vec![qualified, short]
                }
            })
            .unwrap_or_default();
        let mut captures: std::collections::HashMap<usize, Vec<Env>> =
            std::collections::HashMap::new();
        // A variable a method binds (`$b := $x`) shares a binding cell with this
        // frame, as one that a sub binds does: the method seats the new binding
        // in it, and what `$b` was bound to before keeps its value.
        for sym in method_codes
            .iter()
            .flat_map(|(method_code, _)| &method_code.free_var_rebinds)
        {
            if let Some((_, slot)) = outer_lexical_slots.iter().find(|(s, _)| s == sym)
                && !body_scalars.contains(sym)
            {
                self.seat_rebound_slot(code, *slot as usize, *sym);
            }
        }
        for (method_code, signature_reads) in method_codes {
            // A variable the body only writes (`method inc { ++$x }`) is
            // captured like one it reads.
            let mut capture_syms = method_code.free_var_syms.clone();
            let signature_names = signature_reads.clone();
            // So is one a string the body `EVAL`s may name, unless the body
            // declares that name itself.
            let named_by_string = method_code
                .eval_reachable_syms()
                .filter(|sym| !sym.with_str(|name| method_code.locals.iter().any(|l| l == name)));
            for sym in method_code
                .free_var_writes
                .iter()
                .copied()
                .chain(signature_reads)
                .chain(named_by_string)
            {
                if !capture_syms.contains(&sym) {
                    capture_syms.push(sym);
                }
            }
            // The method compiler is deliberately independent of its enclosing
            // scope. Restrict its free reads to lexicals actually in scope at
            // this class declaration, rather than guessing from every slot in
            // this chunk: a class static or later `$x` must not replace the
            // method's normal environment.
            // The class's own name, read by its bare key or, when the class is
            // block-declared, by its type-only key (#18327).
            let captured_type_aliases: Vec<Symbol> = lexical_type_aliases
                .iter()
                .flat_map(|alias| [*alias, crate::term_names::lexical_type_key_sym(*alias)])
                .filter(|alias| capture_syms.contains(alias))
                // A block-declared class (its type-only key bound here) is read
                // by that key in its methods, so a read of the bare key is a
                // same-named scalar of the declaring frame (`$R`), whose cell
                // is captured below.
                .filter(|alias| {
                    !(outer_lexical_slots.iter().any(|(outer, _)| outer == alias)
                        && self
                            .env()
                            .get_sym(crate::term_names::lexical_type_key_sym(*alias))
                            .is_some())
                })
                // So is one the body reads only as a variable: a class body
                // around this one declares it (#24180).
                .filter(|alias| {
                    signature_names.contains(alias)
                        || alias.with_str(crate::term_names::is_lexical_type_key)
                        || names_type_by(&method_code, *alias)
                })
                .collect();
            // A lexical type of an enclosing scope that the method names (its
            // compiler reads it by name, see `lexical_types_in_scope`) is
            // captured with the type object it denotes here, so the method
            // does not resolve it through its caller's env chain (#13014).
            let captured_lexical_types: Vec<(Symbol, Value)> = capture_syms
                .iter()
                .filter(|sym| {
                    !captured_type_aliases.contains(sym)
                        && !outer_lexical_slots.iter().any(|(outer, _)| outer == *sym)
                        && sym.with_str(|name| !name.starts_with(['$', '@', '%', '&']))
                        // `my $Local` in the role body, whose env key a type
                        // `Local` shares. A signature names its types by it.
                        && (signature_names.contains(sym) || !body_scalars.contains(sym))
                })
                .filter_map(|sym| {
                    // A scalar's env key carries no sigil, so `my Reg $instance`
                    // holding its type object also reads as a package here.
                    // Only the type's own binding (named after it) is a type
                    // name; a variable keeps its shared-cell capture.
                    let value = self.env().get_sym(*sym)?;
                    let ValueView::Package(type_name) = value.view() else {
                        return None;
                    };
                    // A lexical type's storage name carries a `\0`-separated
                    // disambiguator after its source-facing name.
                    let source_name = type_name.with_str(|n| {
                        Symbol::intern(n.split_once('\u{0}').map_or(n, |(name, _)| name))
                    });
                    // A block-declared lexical type is read by its type-only
                    // key (#17711, #18327), which names the type too.
                    let named = sym.with_str(|n| {
                        n.strip_prefix(crate::term_names::LEXICAL_TYPE_PREFIX)
                            .map_or(*sym, Symbol::intern)
                    });
                    let names_itself = source_name == named
                        || crate::qualified::unqualified_part(source_name) == named;
                    names_itself.then(|| (*sym, value.clone()))
                })
                .collect();
            // In an `EVAL`'d unit, also a variable of the code that called it,
            // and in a routine one that the routine captured.
            let caller_vars: Vec<(Symbol, Value)> = capture_syms
                .iter()
                .filter(|sym| {
                    !captured_type_aliases.contains(sym)
                        && !captured_lexical_types.iter().any(|(ty, _)| ty == *sym)
                        && !outer_lexical_slots.iter().any(|(outer, _)| outer == *sym)
                })
                .filter_map(|sym| {
                    let cell = self
                        .eval_caller_capture(code, *sym, Some(owner))
                        .or_else(|| self.captured_variable_of_owner(*sym, owner))?;
                    Some((*sym, cell))
                })
                .collect();
            capture_syms.retain(|sym| {
                captured_type_aliases.contains(sym)
                    || captured_lexical_types.iter().any(|(ty, _)| ty == sym)
                    || outer_lexical_slots.iter().any(|(outer, _)| outer == sym)
            });
            let lexsubs = self.bind_lexsub_upvalues(code, &method_code, &mut []);
            // The cells of the variables it reaches past a variable of its own,
            // through `OUTER::`.
            let outer_cells: Vec<(Symbol, Value)> = method_code
                .outer_captures
                .iter()
                .filter_map(|capture| {
                    let key = Symbol::intern(&capture.key);
                    Some((key, self.env().get_sym(key)?.clone()))
                })
                .collect();
            if capture_syms.is_empty()
                && lexsubs.is_empty()
                && caller_vars.is_empty()
                && outer_cells.is_empty()
            {
                continue;
            }
            // A class may be used before its declaring routine returns, so this
            // is a live lexical capture, not merely an escaping-value snapshot.
            // Put each directly-owned captured slot in a shared cell before the
            // method environment takes its copy; later stores in the routine and
            // reads/writes through the method then keep one container.
            let capture_slots: Vec<(Symbol, usize)> = capture_syms
                .iter()
                .filter(|sym| {
                    !captured_type_aliases.contains(sym)
                        && !captured_lexical_types.iter().any(|(ty, _)| ty == *sym)
                })
                .filter_map(|sym| {
                    outer_lexical_slots
                        .iter()
                        .find(|(outer, _)| outer == sym)
                        .map(|(_, slot)| (*sym, *slot as usize))
                })
                .collect();
            // A `&` code variable is boxed too: `my &k` is an ordinary
            // Callable container, and a method that assigns it (`&k = ...`)
            // must share one cell with the declaring frame, or either side's
            // later store leaves the other reading a stale copy (#11046).
            for (sym, slot) in &capture_slots {
                self.box_decl_local_cell_any_sigil(code, *slot);
                if code.is_routine || code.lexically_in_routine {
                    self.share_package_lexical(owner, *sym, *slot);
                }
            }
            let mut env = Env::new();
            // Declaration-time parameter expressions are evaluated from their
            // AST, not from bytecode. Keep their reads in the method capture
            // even when an older/on-demand compiled body did not fold them into
            // `free_var_syms` yet.
            for (sym, slot) in &capture_slots {
                if let Some(value) = self.locals.get(*slot) {
                    env.insert_sym(*sym, value.clone());
                }
            }
            let owner_type = Value::package(Symbol::intern(owner));
            for alias in &captured_type_aliases {
                env.insert_sym(*alias, owner_type.clone());
            }
            for (ty, value) in &captured_lexical_types {
                env.insert_sym(*ty, value.clone());
            }
            let declared_method_capture = crate::sym!("__mutsu_declared_method_capture");
            env.insert_sym(declared_method_capture, Value::int(1));
            // `capture_syms` is already restricted to names that the method
            // reads and that the declaring frame owns as lexical slots. Keep
            // uppercase user variables too (`my constant %META`); the
            // lowercase-only predicate would discard their captures.
            env.retain(|sym, _| {
                *sym == declared_method_capture
                    || captured_type_aliases.contains(sym)
                    || captured_lexical_types.iter().any(|(ty, _)| ty == sym)
                    || (capture_syms.contains(sym)
                        && sym.with_str(|name| {
                            name == "@_"
                                || crate::env::is_plain_user_lexical(name)
                                // A sigilless binding or constant of the
                                // declaring scope (`my \T`, a block's
                                // imported type) lives under its term key.
                                || name.starts_with(crate::term_names::TERM_PREFIX)
                                || (name.starts_with(['@', '%', '&', '$'])
                                    && crate::env::is_user_variable_key(name))
                        }))
                    // A scalar whose name starts uppercase (`my $C`) shares
                    // its sigil-less env key with a type of that spelling, so
                    // the name alone cannot tell them apart; the declaring
                    // frame's own slot can. Without its cell in the capture,
                    // a method of a same-named `class C` resolved `$C` by name
                    // and met the type object its registration binds there.
                    || capture_slots.iter().any(|(slot_sym, _)| {
                        slot_sym == sym
                            && sym.with_str(|name| {
                                name.as_bytes().first().is_some_and(u8::is_ascii_uppercase)
                            })
                    })
            });
            for (amp, routine) in lexsubs {
                env.insert_sym(amp, routine);
            }
            for (sym, value) in caller_vars.into_iter().chain(outer_cells) {
                env.insert_sym(sym, value);
            }
            if !env.is_empty() {
                captures
                    .entry(std::sync::Arc::as_ptr(&method_code) as usize)
                    .or_default()
                    .push(env);
            }
        }
        captures
            .into_iter()
            .map(|(k, v)| (k, std::cell::RefCell::new(v)))
            .collect()
    }

    /// `OpCode::MakeAnonSub`: a bare block (`is_block`) or a parameterless
    /// routine body. See [`Interpreter::build_closure`].
    pub(super) fn exec_make_anon_sub_op(
        &mut self,
        code: &CompiledCode,
        idx: u32,
        cc_idx: Option<u32>,
        is_block: bool,
    ) -> Result<(), RuntimeError> {
        let Stmt::Block(_) = &code.stmt_pool[idx as usize] else {
            return Err(RuntimeError::new("MakeAnonSub expects Block"));
        };
        // Shared per pool slot (`closure_signature`): the block's implicit
        // placeholder parameters are a pure function of its body.
        let signature = code.closure_signature(idx as usize);
        let spec = crate::vm::vm_closure_build::ClosureSpec {
            routine_cell: None,
            name: crate::symbol::well_known::anon(),
            empty_sig: !is_block && signature.params.is_empty() && signature.param_defs.is_empty(),
            signature,
            is_rw: false,
            is_raw: false,
            is_bare_block: is_block,
            return_type: None,
            callable_type: None,
            capture_match_var: is_block,
            freeze_readonly_captures: true,
        };
        let val = self.build_closure(code, idx, cc_idx, spec);
        self.stack.push(val);
        Ok(())
    }

    /// Free variables of a closure being created that were declared in an
    /// enclosing loop body (see `Interpreter::loop_local_vars`). These become the
    /// closure's `owned_captures`: read at call time from its own frozen captured
    /// env so each loop iteration's closure sees its own value (Raku
    /// per-iteration binding), immune to the dual-store slot re-injection.
    /// Value-freeze a *read-only* `:=`-bound loop capture in a just-built closure
    /// env. `my $in := @a[$i]` makes `$in` a `ContainerRef` aliasing an element;
    /// the loop re-points the same lexical each iteration, so a closure that only
    /// READS `$in` (an `owned_capture` not in `captured_mutated_locals`) would
    /// otherwise freeze the shared/re-pointed cell and every iteration's closure
    /// resolves to the loop's final binding (roast S17-lowlevel/lock.t cue tests,
    /// `$out = $in * 10`). A *mutated* capture is boxed into a genuinely-shared
    /// cell by `box_captured_lexicals` and must keep its live `ContainerRef`, so
    /// only the read-only ones are snapshotted to a plain value.
    pub(super) fn freeze_readonly_owned_captures(
        &self,
        code: &CompiledCode,
        cc: &Option<std::sync::Arc<CompiledCode>>,
        owned_captures: &[Symbol],
        env: &mut Env,
        upvalues: &mut [Option<Value>],
    ) {
        let cc_upvalue_syms: &[Symbol] = cc
            .as_ref()
            .map(|c| c.upvalue_syms.as_slice())
            .unwrap_or(&[]);
        for sym in owned_captures {
            // A *mutated* capture is boxed into a genuinely-shared cell by
            // `box_captured_lexicals` and must keep its live `ContainerRef`.
            // The same holds for a free variable the creating code itself writes
            // by name (a `Lock.protect` block bumping its enclosing `$todo`
            // after creating a `cue` callback that reads it): the cell, not a
            // snapshot, is what both of them must see.
            if code.captured_mutated_locals.contains(sym) || code.free_var_writes.contains(sym) {
                continue;
            }
            // And so must a variable that a call is given, whose parameter can
            // write it (`if 1 { my $c = 1; my $f = { $c + 1 }; f($c) }`).
            if !code.scalar_bind_locals.contains(sym)
                && code.needs_cell_unvouched_locals.contains(sym)
            {
                continue;
            }
            // And so must a variable whose container the closure hands out
            // (`for ^3 { my $k = 5; @s.push: { $k } }`): its declaration
            // boxed it, afresh for each iteration. A `:=` alias has no cell of
            // its own, and goes on to the checks below.
            if !code.scalar_bind_locals.contains(sym)
                && code
                    .needs_cell_ref_capture_slots
                    .iter()
                    .any(|slot| code.locals_sym.get(*slot as usize) == Some(sym))
            {
                continue;
            }
            // So must an **rw for-loop parameter**: it aliases the source
            // element, so raku reads *through* it and a later write to the
            // element is visible (`for @a -> $x is rw, $y is rw { $c = -> { $x
            // } }; @a[0] = 99; $c()` is `99`). A single-parameter rw loop binds
            // natively and never registers as loop-local, so it never reached
            // this freeze; a MULTI-parameter one binds through
            // `build_for_bind_stmts`' declaration prefix, which does register,
            // and the deep-deref below turned its element cell into a snapshot.
            // Only *rw* parameters are exempt -- a non-rw one copies, so its
            // per-iteration freeze is correct and stays (`for @a.kv -> $i, $v`
            // reads the iteration's value, not the array's later one).
            if sym.with_str(|s| {
                let bare = s.trim_start_matches('$');
                self.topic_state
                    .active_loop_rw_param_names
                    .iter()
                    .any(|set| set.contains(bare))
            }) {
                continue;
            }
            if !matches!(
                env.get_sym(*sym).map(Value::view),
                Some(ValueView::ContainerRef(_))
            ) {
                continue;
            }
            // A `:=` alias of another variable (`my $y := $outer`, `my \w =
            // $k`) holds that variable's own cell: the binding is that
            // container, which a later write reaches, so the closure keeps the
            // cell (#22400).
            if self.capture_aliases_variable(code, *sym, env) {
                continue;
            }
            // A `:=` bind to an element (`my $x := @src[$i]`) holds the
            // element's own container, which no other local holds: the
            // binding is that container, so a later store into the element
            // reaches the closure (#22828). A cell some other local also holds
            // (`my $x := $i` of a loop parameter) still freezes.
            if code.scalar_bind_locals.contains(sym)
                && self.capture_binds_unowned_cell(code, *sym, env)
            {
                continue;
            }
            // Deep-deref: the per-iteration binding can nest (`$in`'s own cell
            // wrapping the element cell, plus prior iterations' wrappers).
            let mut v = env.get_sym(*sym).cloned().unwrap();
            let mut guard = 0;
            while let ValueView::ContainerRef(_) = v.view() {
                v = v.into_deref();
                guard += 1;
                if guard > 64 {
                    break;
                }
            }
            env.insert_sym(*sym, v.clone());
            // The read path resolves a free var from the upvalue snapshot (Slice
            // E), captured from the creating frame's slot — which holds the same
            // shared `ContainerRef`. Freeze that entry to the snapshot too.
            if let Some(uv_idx) = cc_upvalue_syms.iter().position(|s| s == sym)
                && let Some(slot) = upvalues.get_mut(uv_idx)
            {
                *slot = Some(v);
            }
        }
    }

    /// Whether `sym`'s captured `ContainerRef` is held by no local slot other
    /// than `sym`'s own: a container the binding reached through an element
    /// or an attribute, not another variable's cell.
    // Cost: O(l), l = the frame's locals.
    fn capture_binds_unowned_cell(&self, code: &CompiledCode, sym: Symbol, env: &Env) -> bool {
        let Some(held) = env.get_sym(sym) else {
            return false;
        };
        if !held.is_container_ref() {
            return false;
        }
        let bits = held.nanbox_bits();
        !self.locals.iter().enumerate().any(|(idx, local)| {
            local.nanbox_bits() == bits
                && code.locals_sym.get(idx).is_none_or(|&owner| owner != sym)
        })
    }

    /// Whether the captured `sym` holds a cell another variable of the
    /// creating frame is bound to: a `:=` alias of an outer variable (#22400)
    /// or of one the loop's body declares, whose container is new in each
    /// iteration. A loop's parameter does not count, since its slot is written
    /// again for the next element.
    // Cost: O(n), n = the creating frame's locals; only for a cell capture
    // the freeze would otherwise snapshot.
    fn capture_aliases_variable(&self, code: &CompiledCode, sym: Symbol, env: &Env) -> bool {
        let Some(held) = env.get_sym(sym) else {
            return false;
        };
        if !held.is_container_ref() {
            return false;
        }
        let bits = held.nanbox_bits();
        self.locals.iter().enumerate().any(|(idx, local)| {
            local.nanbox_bits() == bits
                && code.locals_sym.get(idx).is_some_and(|&owner| {
                    owner != sym
                        && !code.for_loop_param_syms.contains(&owner)
                        && !owner.with_str(|name| {
                            self.topic_state
                                .name_bound_by_loop_param(name.trim_start_matches('$'))
                        })
                })
        })
    }

    pub(super) fn compute_owned_captures(
        &self,
        compiled_code: &Option<std::sync::Arc<CompiledCode>>,
    ) -> Vec<Symbol> {
        if self.topic_state.loop_local_vars.is_empty() && self.frame_owned.is_empty() {
            return Vec::new();
        }
        let Some(cc) = compiled_code else {
            return Vec::new();
        };
        // Per-iteration loop captures (Raku fresh-binding): a free var declared in
        // an enclosing loop body froze a distinct value per iteration.
        cc.free_var_syms
            .iter()
            .filter(|sym| {
                self.topic_state.loop_local_vars.iter().any(|set| set.contains(*sym))
                    // ADR-0027: cascade an inherited loop-frozen vouch from the
                    // creating frame (a closure created one closure-CALL deep
                    // from the loop body, e.g. an IIFE factory's returned
                    // block) — but ONLY when the name's currently captured
                    // value is plain, never when it is a `ContainerRef`. A
                    // cell is a live shared binding (already force-installed
                    // by the unconditional cell-overwrite capture-env merge);
                    // re-freezing it here would reintroduce the
                    // `roast/S17-lowlevel/lock.t` stale-snapshot hazard that
                    // `frame_authoritative` deliberately excludes
                    // `owned_captures` from.
                    || (self.frame_owned.contains(sym)
                        && !matches!(
                            self.env().get_sym(**sym).map(Value::view),
                            Some(ValueView::ContainerRef(_))
                        ))
            })
            .copied()
            .collect()
    }

    /// Free vars this closure captures that the CREATING frame vouches for
    /// (`frame_authoritative`) — a never-written, lexically-authoritative value.
    /// Stored in `SubData::authoritative_captures`, installed with overwrite at
    /// call time, and re-seeded into the callee's `frame_authoritative` so the
    /// vouch cascades to deeper closures. This is the runtime counterpart of the
    /// compile-time `propagate_authoritative_down`, which does not reach a closure
    /// the inline `.map`/`.grep` fast path re-compiles (its runtime CompiledCode is
    /// a distinct copy from the one the compile-time pass mutates). Kept separate
    /// from loop `owned_captures`, which may be concurrently-mutated shared cells
    /// and must NOT be propagated as authoritative (a reader thread would freeze a
    /// stale snapshot — `roast/S17-lowlevel/lock.t`'s condition-variable busy-wait).
    ///
    /// Returns `(authoritative, own_cell)`. `own_cell` is the cell-valued part
    /// (`SubData::own_cell_captures`): the free vars that are the creating
    /// routine's OWN written `my`s boxed as live shared cells
    /// (`needs_cell_unvouched_*`), plus a vouched name whose captured value is a
    /// cell. Such a name is lexically nearer than a same-named package-body
    /// `my`, but it is written, so it must stay out of `authoritative` (whose
    /// members are installed with overwrite and suppress write-back) (#11718).
    // Cost: O(f * (v + u)), f = the closure's free vars, v = vouched names, u =
    // the creator's unvouched own locals.
    pub(super) fn compute_authoritative_captures(
        &self,
        code: &CompiledCode,
        compiled_code: &Option<std::sync::Arc<CompiledCode>>,
    ) -> (Vec<Symbol>, Vec<Symbol>) {
        let own_cells = !code.needs_cell_unvouched_locals.is_empty()
            || !code.needs_cell_captured_containers.is_empty();
        if self.frame_authoritative.is_empty() && !own_cells {
            return (Vec::new(), Vec::new());
        }
        let Some(cc) = compiled_code else {
            return (Vec::new(), Vec::new());
        };
        let is_cell = |sym: &Symbol| {
            matches!(
                self.env().get_sym(*sym).map(Value::view),
                Some(ValueView::ContainerRef(_))
            )
        };
        let mut authoritative = Vec::new();
        let mut own_cell = Vec::new();
        for (i, sym) in cc.free_var_syms.iter().enumerate() {
            let vouched = self.frame_authoritative.contains(sym);
            // Outside the block that declares the name here, it means a
            // variable of an enclosing scope.
            let means_outer = matches!(cc.free_var_parent_slots.get(i), Some(None))
                && code.free_var_syms.contains(sym);
            let own = own_cells
                && !means_outer
                && (code.needs_cell_unvouched_locals.contains(sym)
                    || code.needs_cell_captured_containers.contains(sym));
            if !(vouched || own) {
                continue;
            }
            if is_cell(sym) {
                own_cell.push(*sym);
            } else if vouched {
                authoritative.push(*sym);
            }
        }
        (authoritative, own_cell)
    }

    /// Capture the closure's environment as an *upvalue snapshot* (single-store
    /// Slice E): instead of flattening the whole lexical env into the closure
    /// (`clone_env`), capture only the names the closure body (and its nested
    /// closures) can actually observe.
    ///
    /// The invariant that makes this safe: a closure body references an outer
    /// **user lexical** only through a `GetGlobal`-family opcode, so the compiler's
    /// `free_var_syms` set already lists every such name. The *other* names a body
    /// can read — `self` (attribute access), special vars (`$_`, `$/`, `$!`,
    /// `$?FILE`, …), dynamic vars (`$*…`), match captures, `&?ROUTINE`/`&?BLOCK`,
    /// and type names — go through dedicated opcodes the free-var scan cannot see,
    /// but they are all *system* names rather than plain user lexicals. So the
    /// capture keeps: free variables, the `__mutsu_*` shadow-meta, and every name
    /// that is not a plain user lexical ([`crate::env::is_plain_user_lexical`]). It
    /// drops only the bulk non-free plain user lexicals, which the body provably
    /// cannot reference.
    ///
    /// Reflective programs (`EVAL` / `CALLER::` / symbolic deref) keep the
    /// whole-env snapshot because they can read a caller lexical under any name.
    /// Inline/stored-body consumers no longer widen closure capture: their exact
    /// dependencies are represented by `free_var_syms` and the per-consumer slot
    /// sets from ADR-0018.
    ///
    /// **Slice E Part 2 (the upvalue read):** a free variable that is one of *this*
    /// frame's own locals is read straight from the slot store
    /// (`self.locals[slot]`, the live upvalue), not from `env`. This is what lets
    /// `compute_needs_env_sync` drop its closure-driven flush (branch #2): the
    /// closure no longer depends on the parent frame mirroring that local into
    /// `env` before capture. Ancestor free variables (no slot here) and the system
    /// names still come from the flattened env, where they always live. Mutation
    /// *propagation* back to the parent is unchanged — it flows through the reverse
    /// `env_dirty` path and, for captured-and-mutated locals, the shared
    /// `ContainerRef` cell that `box_captured_lexicals` installs in both the slot
    /// and `env`.
    // Cost: O(f * d + n + l) per closure creation, f = free vars (probed by name in each
    // of the d tiers of the creating chain), n = entries of the chain's narrow (< 32) top
    // tiers (copied), l = the shared system-name layers (`Env::layered_capture`); plus a
    // memo build O(c) for a tier whose system names changed since its last capture.
    pub(super) fn capture_closure_env(
        &mut self,
        code: &CompiledCode,
        cc: &Option<std::sync::Arc<CompiledCode>>,
    ) -> Env {
        let Some(cc) = cc else {
            return self.clone_env();
        };
        // The whole-env-by-name capture is needed only when a lexical in this
        // closure's reach can be named dynamically. The process-global latch
        // says the *program* contains such a spelling somewhere; `cc`'s own
        // flag says THIS closure (or one nested in it) does. Requiring both
        // keeps the filtered upvalue capture for the ordinary closures of a
        // program that merely loaded a module containing an `EVAL` — the
        // monotonic, process-global deoptimization #7565 measured, where a bare
        // `use Test` made every closure creation clone the importer's whole env
        // and every closure call merge it back key by key.
        if crate::opcode::reflective_name_access_possible() && cc.needs_reflective_capture {
            // The creating frame's scalars the closure reads through its
            // capture are shared cells, so a write after this point reaches it
            // (ADR-12529 phase 3; the compiler put them in `needs_cell_locals`).
            // Only a closure that names lexicals by string reads them through
            // its capture ahead of its callers; a `gather`/`whenever` body
            // runs against the live env and keeps the plain copy.
            // Created in an `EVAL`'d unit's mainline: the capture stands for
            // that unit's outermost scope, which the program scope does not
            // hold (ADR-12529 A1 (c), #18787).
            let eval_unit = cc.static_name_lookup && cc.eval_mainline_closure;
            let at_program_scope =
                cc.static_name_lookup && !eval_unit && !self.env().chain_has_frame_root();
            // At program scope too: the closure's frame links to the live
            // program scope, but on another thread (`start { EVAL ... }`)
            // that scope is the worker's env copy, so only a shared cell
            // carries a write back (ADR-16595 slice 5).
            if cc.static_name_lookup {
                self.box_locals_for_reflective_capture(code, None);
            }
            // At program scope the closure's frame links to the live program
            // scope, but the nested blocks it was created in are not part of
            // it: their lexicals are shared as cells and answered from the
            // capture first (#13595).
            // An `is dynamic` lexical stays the dynamic scope's: `$CALLER::a`
            // in the closure must reach its caller's `$a`.
            let block_names = at_program_scope
                .then(|| {
                    let mut names = self.env().block_lexicals_above_program_scope();
                    names.retain(|sym| !self.is_var_dynamic(sym.as_str()));
                    names
                })
                .filter(|names| !names.is_empty());
            if let Some(names) = &block_names {
                self.box_locals_for_reflective_capture(code, Some(names));
            }
            // The creating frame's lexical scope, not its callers': a static
            // link in the chain hides what it skips (ADR-12529 phase 3).
            let mut flat = if cc.static_name_lookup {
                self.env().flattened_static_view()
            } else {
                self.clone_env()
            };

            // Even when capturing the whole env by name, a slot-only local (a
            // pointy-block/sub parameter that this frame never mirrors into `env`,
            // e.g. `-> $r { * ~~ /<$r>/ }` where `$r` is read only inside a stored
            // regex) can be missing from the cloned env. Pull this frame's
            // free-var slots from the live local store so such captures survive.
            for (i, sym) in cc.free_var_syms.iter().enumerate() {
                if let Some(slot) = self.resolve_capture_slot(
                    code,
                    &cc.free_var_parent_slots,
                    &cc.captures_own_declaration,
                    i,
                    *sym,
                ) && let Some(val) = self.locals.get(slot)
                {
                    flat.insert_sym(*sym, val.clone());
                }
            }
            // ADR-0024 §4: a closure created while a mainline named sub's frame
            // is running must capture the SAME cells the sub itself resolves
            // free variables through, overriding whatever the (possibly
            // shadowed) env/slot capture above just wrote.
            self.inject_mainline_lexical_captures(cc, &mut flat);
            self.inject_file_variables(code, cc, &mut flat);
            // `$OUTER::x` inside this closure reads the *enclosing* binding of `x`,
            // which is captured into `flat` right now. But when the closure runs,
            // its own frame may overwrite that name in the live env (most commonly
            // the topic `$_`: a bare `sub {...}` establishes a fresh `$_ = Any`).
            // OUTER:: is lexical, so snapshot the captured enclosing value under a
            // reserved key the running frame never touches; `get_outer_var` reads
            // it back regardless of any later same-name overwrite.
            for name in &cc.outer_ref_names {
                if let Some(val) = flat.get(name).cloned() {
                    flat.insert(MetaNs::Outer.owned_key_for_str(name), val);
                }
            }
            // Drop the closure's own params/locals (e.g. a WhateverCode's `_`
            // topic param) so a stale enclosing `for`/map topic is not inherited
            // and later leaked back to the caller.
            // An `EVAL`'d unit's capture is that unit's outermost scope, which
            // `CALLER::UNIT::` reads from the closure's frame: a plain lexical
            // the closure redeclares stays the unit's binding there (the frame
            // shadows it by its own tiers).
            for name in &cc.locals {
                if !cc.free_var_syms.iter().any(|s| s.with_str(|x| x == name))
                    && !(eval_unit && crate::env::is_plain_user_lexical(name))
                {
                    flat.remove_sym(Symbol::intern(name));
                }
            }
            // `__mutsu_callable_type` is closure-IDENTITY metadata (e.g. the
            // WhateverCode marker), set on the genuine closure's own env AFTER
            // capture (see the `is_whatever_code` insert in the caller). It must
            // never be inherited: an ordinary inner block created inside a
            // WhateverCode body would otherwise capture the marker and be
            // mis-treated as a WhateverCode itself — e.g. the `.map` loop would
            // then hold `$_` at the outer topic instead of binding it to the
            // element (`*.map({ $_ })` saw the whole list, not each item).
            flat.remove_sym(crate::symbol::well_known::callable_type());
            // Attribute-twigil keys are per-frame materializations of `self`'s
            // attributes — never snapshot them (see the filtered branch below).
            // Nor a dynamic variable, which is the callers' (#24147).
            flat.retain(|k, _| !k.is_attr_twigil_env_key() && !k.is_dynamic_var_env_key());
            self.materialize_bare_callees(cc);
            self.capture_bare_callees(cc, &mut flat);
            self.carry_code_object_ids(cc, &mut flat);
            // Taken while the program scope itself runs: the closure's frame
            // links to the live program scope when it is called (ADR-12529),
            // so its scalars need no cells.
            if eval_unit {
                flat.mark_eval_unit_capture();
            } else if at_program_scope {
                flat.mark_program_scope_capture();
                if let Some(names) = block_names {
                    flat.set_program_scope_block_names(names);
                }
            } else if self.env().runs_in_activation_frame() {
                flat.mark_activation_capture();
            }
            return flat;
        }
        // Both sets are pure functions of `cc`, so they are built once per chunk
        // rather than re-collected on every closure creation (this runs for every
        // `.map({...})` / callback literal in a loop). `own_locals` compares by
        // `Symbol` instead of by `&str`: `locals_sym` is the interned twin of
        // `locals`, so membership is identical without hashing the key's string.
        let free = cc.capture_free_var_set();
        // The closure's own parameters/locals (e.g. a WhateverCode's `_` param)
        // shadow any same-named enclosing binding, so they must NOT be inherited
        // from the creating frame's env. Capturing the enclosing `_` (a `for`/map
        // topic) into a `_`-param WhateverCode would leak that stale topic back to
        // the caller on return (`* ~~ /<$r>/` invoked inside a grep-in-`for`).
        let own_locals = cc.capture_local_set();
        // Keep only the upvalue set, shadow-meta, and system names. The filter
        // reads only the KEY, so the system names a tier contributes are a pure
        // function of that tier: each wide tier memoizes them once
        // (`Tier::capture_sys`) and the capture refers to that memo as a shared
        // layer instead of copying it (`Env::layered_capture`, #9170). What is
        // copied is only the closure's own: its free variables (probed by name,
        // `capture_probe_keys`), the volatile system names, and the narrow
        // frame tiers it was created in.
        let probe = cc.capture_probe_keys();
        let keep = |k, _v: &Value| capture_keeps(k, free, own_locals);
        let mut env =
            match self
                .env()
                .layered_capture(&keep, probe, cc.capture_hidden_set().cloned())
            {
                Some(env) => env,
                // A chain with tombstones: the flat copy, which can express them.
                None => self.env().filtered_flat_capture(&keep, probe),
            };
        self.finish_closure_capture(code, cc, &mut env);
        if cc.eval_mainline_closure && crate::parser::static_outer_latch::static_outer_observed() {
            self.capture_eval_unit_lexicals(code, &mut env);
        }
        if cc.static_name_lookup && cc.eval_mainline_closure {
            env.mark_eval_unit_capture();
        } else if cc.static_name_lookup && !self.env().chain_has_frame_root() {
            env.mark_program_scope_capture();
        } else if self.env().runs_in_activation_frame() {
            // Created in a sub frame linked to its declaring activation
            // (#12692): the closure's outer is that frame, whose capture it
            // carries, so it links the same way.
            env.mark_activation_capture();
        }
        env
    }

    /// The per-creation half of [`Self::capture_closure_env`]: everything that
    /// depends on the CREATING frame's live state rather than on the visible
    /// env, so it must run afresh for every closure — including one whose
    /// filtered env came back from the memo.
    fn finish_closure_capture(&mut self, code: &CompiledCode, cc: &CompiledCode, env: &mut Env) {
        // Upvalue read: override this frame's own free-var slots with the live
        // local value. Authoritative even after the closure-driven env flush is
        // gone (a slot-only local is no longer mirrored into `env`).
        for (i, sym) in cc.free_var_syms.iter().enumerate() {
            // `self`, `?CLASS` and `?ROLE` travel in the closure's record
            // (`SubData::fixtures`), not in its captured env (ADR-14843).
            // A dynamic variable is looked up through the callers when the
            // closure runs: it does not outlive the frame that declares it
            // (#24147, `env_tier::capture_never_keeps`).
            if sym.is_frame_fixture() || sym.is_dynamic_var_env_key() {
                continue;
            }
            if let Some(slot) = self.resolve_capture_slot(
                code,
                &cc.free_var_parent_slots,
                &cc.captures_own_declaration,
                i,
                *sym,
            ) && let Some(val) = self.locals.get(slot)
            {
                env.insert_sym(*sym, val.clone());
            } else {
                self.capture_activation_binding(*sym, env);
            }
        }
        // An enum key the closure reads is lexical to its declaring scope: carry
        // that scope's binding (kept under the enum-key namespace, which the
        // free-variable filter does not name) so the closure still sees it once
        // the declaring routine has returned.
        if crate::runtime::enum_bare_names::enum_bare_keys_in_use() {
            for key in cc.free_enum_bare_keys() {
                if let Some(val) = self.env().get_sym(*key) {
                    env.insert_sym(*key, val.clone());
                }
            }
        }
        // ADR-0024 §4: see the identical override in the reflective path above.
        self.inject_mainline_lexical_captures(cc, env);
        self.inject_file_variables(code, cc, env);
        // A bare call records only its sigilless callee in bytecode, so it is
        // not normally part of `free_var_syms`. Preserve an existing lexical
        // code binding for each callee the closure (or a nested closure it may
        // create later) actually references. This is the escape gate for an
        // imported sub installed by `use` inside EVAL: closing its ImportScope may remove
        // the registry alias, while the escaping closure still owns `&name`.
        self.materialize_bare_callees(cc);
        self.capture_bare_callees(cc, env);
        self.carry_code_object_ids(cc, env);
    }

    /// ADR-0024 §4: while [`Self::mainline_lexical_frame_active`] holds (a
    /// mainline named sub's frame is running), override each of `cc`'s free
    /// variables that has a `unit_lexicals[MAINLINE_UNIT_KEY]` entry with its
    /// shared cell, in place of whatever the ordinary env/local-slot capture
    /// wrote for it. Without this, a closure created inside the sub (e.g.
    /// `.map({ $y })`) would capture whatever the CALLING frame's env holds
    /// under that name — the shadow, if the sub was called from inside a
    /// shadowing block — instead of the sub's own true lexical binding
    /// (ADR-0024 row 3). A closure created inside a plain (non-mainline)
    /// frame is unaffected: the predicate is false there, so this is a no-op.
    /// Box every plain scalar of the creating frame that `needs_cell_locals`
    /// names into a shared cell (slot and env alike), before an escaping
    /// reflective closure copies the frame's scope: the closure reads them by
    /// name through its capture, ahead of its callers, so a snapshot would miss
    /// the frame's later writes (ADR-12529 phase 3). Only a slot whose value is
    /// the name's visible env binding is boxed, since boxing rebinds the name.
    /// `only`, when given, limits the boxing to those names.
    // Cost: O(l), l = the creating frame's locals.
    fn box_locals_for_reflective_capture(
        &mut self,
        code: &CompiledCode,
        only: Option<&rustc_hash::FxHashSet<Symbol>>,
    ) {
        if code.needs_cell_locals.is_empty() || code.locals_sym.len() != code.locals.len() {
            return;
        }
        for idx in 0..code.locals.len() {
            let sym = code.locals_sym[idx];
            if only.is_some_and(|names| !names.contains(&sym)) {
                continue;
            }
            // Only the slot that is this name's visible binding: a name can
            // own several slots (one per shadowing block), and boxing puts the
            // cell under the name in the env as well.
            if code.needs_cell_locals.contains(&sym)
                && idx < self.locals.len()
                && !self.locals[idx].is_container_ref()
                && self
                    .env()
                    .get_sym(sym)
                    .is_some_and(|v| v.same_binding(&self.locals[idx]))
            {
                self.box_decl_local_cell(code, idx);
                sym.with_str(|name| self.decide_captured_local_writable(&self.locals[idx], name));
            }
        }
    }

    pub(super) fn inject_mainline_lexical_captures(&self, cc: &CompiledCode, env: &mut Env) {
        self.inject_lexsub_alias_captures(cc, env);
        let Some(bucket) = self.active_unit_lexical_bucket() else {
            return;
        };
        let table = self.lexicals.unit_lexicals.read();
        let Some(mainline) = table.get(bucket) else {
            return;
        };
        for (i, sym) in cc.free_var_syms.iter().enumerate() {
            // The running sub declares the variable itself: that one is in
            // scope where the closure stands, not the mainline's (#25706).
            if matches!(cc.free_var_parent_slots.get(i), Some(Some(_))) {
                continue;
            }
            // A routine has a `$_` of its own, which a `given` in it rebinds:
            // the closure's topic is the running frame's, never the mainline's.
            if *sym == crate::symbol::wk::topic() {
                continue;
            }
            // The running sub's declaring activation binds it (#12692).
            if self.env().frame_capture_holds(*sym) {
                continue;
            }
            // The running closure holds the variable of a block.
            if self.frame_held_cell(*sym).is_some() {
                continue;
            }
            if let Some(cell) = sym.with_str(|s| mainline.get(s).cloned()) {
                env.insert_sym(*sym, cell);
            }
        }
    }

    /// Register the deferred routines among `cc`'s bare callees, which
    /// [`Self::capture_bare_callees`] resolves through a `&self` read
    /// (ADR-21203).
    // Cost: O(1) when nothing is pending; otherwise O(c), c = bare callees.
    fn materialize_bare_callees(&mut self, cc: &CompiledCode) {
        if !self.types.routines().functions.has_pending() {
            return;
        }
        for &name in cc.bare_callee_names() {
            self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
                name,
            ));
        }
    }

    fn capture_bare_callees(&self, cc: &CompiledCode, env: &mut Env) {
        // Import aliases only need this escape gate for re-entrant source EVAL:
        // ordinary module/package execution retains its lexical registry state
        // through the existing module-scope machinery.
        if self.env().get_sym(crate::symbol::wk::in_eval()).is_none() {
            return;
        }
        for name in cc.bare_callee_names() {
            let resolved_name = name.resolve();
            if self.has_proto(&resolved_name) || self.has_multi_candidates_unindexed(&resolved_name)
            {
                continue;
            }
            let code_name = name.with_str(|name| format!("&{name}"));
            let code_sym = Symbol::intern(&code_name);
            let Some(def) = self
                .resolve_function(&resolved_name)
                .map(|def| (*def).clone())
            else {
                // No registry entry left to classify: the import alias this
                // gate exists for has already been popped (its `ImportScope` closed),
                // which is exactly the state a closure created by an OUTER
                // EVAL-returned closure runs in. A live lexical `&name` — the
                // one this very gate pinned into the outer closure — is then
                // the only surviving binding, so carry it into the inner
                // capture, which filters plain `&user-name` keys out (they are
                // not free variables). `t/eval-closure-imported-sub.t`.
                if !env.contains_key_sym(code_sym)
                    && let Some(value) = self.env().get_sym(code_sym)
                {
                    env.insert_sym(code_sym, value.clone());
                }
                continue;
            };
            // Same-package routines continue to use normal compiled/registry
            // dispatch. A different defining package means this bare name is a
            // lexical import alias; pinning just those aliases avoids changing
            // ordinary closure dispatch throughout the program.
            if def
                .package
                .with_str(|package| package == self.current_package())
            {
                continue;
            }
            let id_key =
                crate::runtime::runtime_var_meta::callable_id_key_for_syms(def.package, def.name);
            if !env.contains_key_sym(code_sym)
                && let Some(value) = self.env().get_sym(code_sym)
            {
                env.insert_sym(code_sym, value.clone());
            } else if !env.contains_key_sym(code_sym) {
                env.insert_sym(code_sym, self.sub_value_from_function_def(def));
            }
            // The alias's registration marker travels with it: the ordinary
            // capture filter drops every `__mutsu_callable_id::` key (they are
            // read from the live env, which still has them), but this closure's
            // EVAL scope is about to be popped, taking the marker with it.
            if !env.contains_key_sym(id_key)
                && let Some(value) = self.env().get_sym(id_key)
            {
                env.insert_sym(id_key, value.clone());
            }
        }
    }

    /// The cell in `slot` of the running frame when it is that of a variable
    /// `sym` of an inner block whose name means, elsewhere in the frame, one of
    /// a scope around it (`{ my $n = 5; { $n }() }; $n`).
    // Cost: O(f) when `sym` needs a cell, f = the frame's free variables.
    pub(super) fn inner_block_variable_cell(
        &self,
        code: &CompiledCode,
        sym: Symbol,
        slot: u32,
    ) -> Option<Value> {
        if !code.needs_cell_unvouched_locals.contains(&sym)
            || !code.free_var_syms.contains(&sym)
            || code.locals_sym.get(slot as usize) != Some(&sym)
        {
            return None;
        }
        let own = self.locals.get(slot as usize)?;
        own.is_container_ref().then(|| own.clone())
    }

    /// Build the closure's upvalue array (aligned with `cc.upvalue_syms`) from the
    /// creating frame's current bindings. Each entry resolves from the creating
    /// frame's own local slot first (authoritative in the single-store model —
    /// after `box_captured_lexicals` a mutated/escaping lexical's slot holds the
    /// shared `ContainerRef` cell, so the snapshot clones the live cell), then the
    /// enclosing env (transitive captures / outer-frame lexicals). A read-only
    /// scalar that is never mutated resolves to its plain value. `GetUpvalue` later
    /// dereferences a `ContainerRef`, so a boxed capture stays coherent with the
    /// creator.
    pub(super) fn capture_upvalues(
        &self,
        code: &CompiledCode,
        cc: &Option<std::sync::Arc<CompiledCode>>,
    ) -> Vec<Option<Value>> {
        let Some(cc) = cc else {
            return Vec::new();
        };
        if cc.upvalue_syms.is_empty() {
            return Vec::new();
        }
        cc.upvalue_syms
            .iter()
            .enumerate()
            .map(|(i, sym)| {
                // A dynamically registered method may seed a captured lexical
                // into a local slot as a plain value. If that name is itself a
                // free variable of this frame, keep the defining cell from the
                // method's captured env ahead of that slot copy. Otherwise an
                // inner closure would snapshot the slot as non-cell and later
                // resolve the same name through its caller chain.
                // Not so for the variable of an inner block, beside which the
                // frame means the outer one after the block.
                let of_inner_block = matches!(cc.upvalue_parent_slots.get(i), Some(Some(_)))
                    && code.local_hides_outer(*sym);
                let capture_view = (!of_inner_block && code.free_var_syms.contains(sym))
                    .then(|| self.env().capture_view());
                let inherited_cell = capture_view
                    .as_ref()
                    .and_then(|view| view.get(sym))
                    .filter(|value| value.is_container_ref());
                // Every look-up by name below would answer the enclosing one.
                if let Some(Some(slot)) = cc.upvalue_parent_slots.get(i)
                    && let Some(own) = self.inner_block_variable_cell(code, *sym, *slot)
                {
                    return Some(own);
                }
                // Resolve the creating frame's current binding: an inherited
                // captured cell, then own local slot, then the enclosing env.
                // Whether `resolved` is this frame's own slot of `sym`.
                let mut from_own_slot = false;
                // A block's variable in a package body that no code assigns to
                // again has no cell; found by name, once the routine is gone,
                // it would be the body's.
                if let Some(held) = self.body_block_value(code, *sym) {
                    return Some(held);
                }
                // Nor does the variable of a routine around the running nested
                // sub, which the sub holds as an alias.
                if let Some(held) = self.nested_sub_binding(code, *sym) {
                    return Some(held);
                }
                // The variable of the package body that the creating routine is
                // declared in, as the routine itself reads it: the env may show
                // the caller's of the name.
                // The variable of the running package body, declared further
                // down: the closure finds it in the package's store by then,
                // and what this frame has under the name is one around it.
                if cc.package_home(*sym) == Some(self.current_package_sym())
                    && !self
                        .lexicals
                        .package_lexicals
                        .read()
                        .get(self.current_package_sym().as_str())
                        .is_some_and(|names| names.contains_key(sym.as_str()))
                {
                    return None;
                }
                // A slot of the name that the closure does not see belongs to a
                // later block.
                let slotless = code.local_slots_of(*sym).is_empty()
                    || (matches!(cc.upvalue_parent_slots.get(i), Some(None))
                        && !cc.captures_own_declaration.contains(sym));
                let package_body = || {
                    slotless
                        .then(|| {
                            // Declared in an inner block of the body, it is
                            // nearer than the body's.
                            self.escaping_our_write_cell(code, sym.as_str())
                                .or_else(|| self.body_block_cell(code, *sym))
                                // Taken from the file around the package.
                                .or_else(|| self.eval_unit_package_capture(sym.as_str()))
                                .or_else(|| self.package_body_routine_read(code, sym.as_str()))
                                .or_else(|| self.our_variable_for_capture(code, *sym))
                                .or_else(|| self.our_scalar_of_routine(code, *sym))
                                .or_else(|| self.file_variable_of_routine(code, cc, *sym))
                        })
                        .flatten()
                };
                let resolved = if let Some(val) = package_body() {
                    // An `our @x`/`our %x` of the package is shared through
                    // its node. Found by name once the routine is gone, it
                    // would be the caller's variable of the spelling.
                    if !val.is_container_ref()
                        && sym.with_str(|s| s.starts_with(['@', '%']))
                        && self
                            .our_variable_for_capture(code, *sym)
                            .is_some_and(|ours| ours.same_binding(&val))
                    {
                        return Some(val);
                    }
                    val
                } else if let Some(val) = inherited_cell {
                    val.clone()
                } else if let Some(slot) = self.resolve_capture_slot(
                    code,
                    &cc.upvalue_parent_slots,
                    &cc.captures_own_declaration,
                    i,
                    *sym,
                ) && let Some(val) = self.locals.get(slot)
                {
                    from_own_slot = code.locals_sym.get(slot) == Some(sym);
                    val.clone()
                } else if let Some(j) = code.upvalue_syms.iter().position(|s| s == sym)
                    && let Some(Some(val)) = self.upvalues.get(j)
                    && sym.with_str(|s| s.starts_with(['@', '%']))
                    && is_frozen_container(val)
                {
                    // The creating closure froze this container itself (a
                    // fixed binding of an enclosing frame, below): hand it on.
                    return Some(val.clone());
                } else if sym
                    .with_str(|s| s.starts_with('&') || crate::term_names::is_lexical_type_key(s))
                    && let Some(j) = code.upvalue_syms.iter().position(|s| s == sym)
                    && let Some(Some(val)) = self.upvalues.get(j)
                {
                    // The creating closure captured this `&name` or type
                    // itself: hand
                    // its binding on (see `compute_upvalues`'s transit
                    // upvalues). It is frozen below on the same terms.
                    return Some(val.clone());
                } else {
                    self.env().get_sym(*sym).cloned().unwrap_or(Value::NIL)
                };
                // Freeze ONLY a shared `ContainerRef` cell into the upvalue array:
                // reading it always tracks the creator's container, so it is
                // unconditionally correct (and skips an env HashMap lookup). A
                // non-cell value is NOT frozen (`None`) -> `GetUpvalue` reads it
                // live from env, exactly preserving the env-capture behavior.
                //
                // We deliberately do NOT snapshot a non-cell "constant" capture by
                // value: mutsu's compile-time mutation analysis is incomplete (it
                // does not see writes from separately-registered role/class methods
                // or rw-arg sinks like `cas`), so a value that merely *looks*
                // read-only can in fact be mutated by another scope/thread
                // (S12-construction/roles-6e.t). Promoting such constants to
                // by-value snapshots requires a complete mutation analysis and is
                // deferred to a later phase.
                //
                // The one non-cell value that IS frozen is a readonly
                // `&`-parameter of the creating code (`sub apply(&f, &p) {
                // -> @x { &p(@x) } }`): no assignment, bind or rw sink can
                // reach that binding during the invocation, so the snapshot
                // is the binding (ADR-12529 §2.1).
                // A routine-nested sub reads its declaring routine's readonly
                // parameter through an alias that holds the value itself, not
                // a cell (`lexsub_alias_cell`): that binding is just as fixed,
                // so a closure the sub creates freezes it too.
                if resolved.is_container_ref()
                    || (!resolved.is_nil()
                        && (code.readonly_code_params.contains(sym)
                            // A readonly loop parameter is fixed for the
                            // iteration creating this closure (#19406).
                            || code.readonly_loop_params.contains(sym)
                            || (code.free_var_syms.contains(sym)
                                && self.lexsub_alias_is_readonly_snapshot(*sym, &resolved))))
                    // An `@`/`%` local whose binding nothing changes after its
                    // declaration (`fixed_container_locals`): the container is
                    // the binding, and every in-place write reaches it.
                    || (from_own_slot
                        && code.fixed_container_locals.contains(sym)
                        && (is_frozen_container(&resolved)
                            // A `my &name` holding a code value: the value is
                            // the binding, as for a readonly `&`-parameter.
                            || (sym.with_str(|s| s.starts_with('&'))
                                && matches!(resolved.view(), ValueView::Sub(_)))))
                    // A lifted `BEGIN <expr>`'s unit-level value slot: the
                    // prologue assigns it once, before any routine of the unit
                    // runs, and nothing writes it after.
                    || (!resolved.is_nil()
                        && sym.with_str(crate::anon_names::is_begin_value_slot))
                    // The binding of a lexical type (`my class A`): its
                    // declaration is the only store. The look-up by name would
                    // find a same-named type of the unit first (ADR-23781).
                    || (!resolved.is_nil()
                        && sym.with_str(crate::term_names::is_lexical_type_key))
                {
                    Some(resolved)
                } else {
                    None
                }
            })
            .collect()
    }

    /// Box-on-capture (lever C Slice 2): a closure captures the *container* of a
    /// closed-over lexical scalar, not a frozen value — but only for the lexicals
    /// that actually need it: an enclosing-scope local that is BOTH captured by a
    /// closure AND mutated after declaration (`code.captured_mutated_locals`,
    /// computed by the compiler). Before snapshotting the env into the new
    /// closure's `data.env`, replace such a free variable (which has a slot in
    /// `code.locals`) with a shared `ContainerRef` in BOTH the slot and the env.
    /// The env snapshot then shares the same `Arc`, so:
    ///
    /// - mutation of the lexical *after* capture is visible to the closure
    ///   (`my $x=1; my $c={$x}; $x=2; $c()` -> 2, in or out of a loop), and
    /// - sibling closures share one cell
    ///   (`my $v=0; my $g={$v}; my $s=->$n{$v=$n}; $s(42); $g()` -> 42).
    ///
    /// Per-iteration freshness is preserved because a loop-body `my` redeclaration
    /// resets the stale ContainerRef in the slot+env each iteration (see
    /// exec_set_local_op vardecl handling), so the next closure boxes a fresh
    /// cell. Read-only / declaration-only captures are deliberately NOT boxed:
    /// they don't need container identity, and boxing them (e.g. Test's
    /// `lives-ok {...}` closing over a surrounding `$obj` / type object / Mix)
    /// would hide the value behind a ContainerRef and trip the many code paths
    /// that don't yet deref one (immutability, type-object dispatch, `.kv` rw
    /// writeback). Arrays / hashes / subs / type objects are reference-shared
    /// already and untouched.
    /// A binding cell has a plain `ContainerRef` as its content. An itemized
    /// nested reference is instead the value of a scalar's own share holder.
    ///
    /// Rakudo's closure reads the lexical *pad slot*, so it sees a later
    /// `$a := X`, while a second name bound earlier (`my $f := $a`) holds the
    /// old container and does not follow (#9207). mutsu's closure captures a
    /// cell, not the slot, so a captured lexical that is rebound after the
    /// capture gets one more level of indirection: the frame slot, its env
    /// entry and every capturing closure share the binding cell `B`, whose
    /// content is the container `C`. Reads collapse the chain
    /// (`Value::with_deref`), a plain write goes through to `C`
    /// (`Value::store_through_cell`), a `:=` bind of another name to `$a`
    /// takes `C`, and a rebind of `$a` replaces `B`'s content
    /// (`Self::reseat_binding_cell`). The same shape is what an rw-parameter
    /// rebind already leaves behind (#8759), so it needs no new reader.
    pub(crate) fn binding_cell_of(v: &Value) -> Option<crate::gc::Gc<crate::value::ContainerCell>> {
        match v.view() {
            ValueView::ContainerRef(arc) => {
                let inner = arc
                    .lock()
                    .unwrap_or_else(std::sync::PoisonError::into_inner);
                (inner.is_container_ref() && !inner.container_ref_is_itemized())
                    .then(|| arc.clone())
            }
            _ => None,
        }
    }

    /// The cell that holds the VALUE behind `cell`: `cell` itself, or -- when
    /// it is a binding cell (see [`Self::binding_cell_of`]) -- the container at
    /// the end of its chain. A read-modify-write (`$x++`, `$x += 1`) steps this
    /// cell; stepping a binding cell instead would overwrite the binding with
    /// a bare value and cut the variable loose from its container (#10826).
    /// An itemized nested reference is the scalar's value, so its outer cell
    /// is the RMW target.
    // Cost: O(c), c = binding cells chained in front of the value cell (1 in
    // practice).
    pub(crate) fn value_cell_of(
        cell: &crate::gc::Gc<crate::value::ContainerCell>,
    ) -> crate::gc::Gc<crate::value::ContainerCell> {
        let mut cell = cell.clone();
        loop {
            let inner = cell
                .lock()
                .unwrap_or_else(std::sync::PoisonError::into_inner)
                .clone();
            match inner.view() {
                ValueView::ContainerRef(next) if !inner.container_ref_is_itemized() => {
                    cell = next.clone()
                }
                _ => return cell,
            }
        }
    }

    /// `=:=` of two operands that arrived as values: the same container, a
    /// binding cell standing for the one it is bound to. A container is never
    /// a plain value.
    // Cost: O(c), c = binding cells chained in front of the value cells.
    pub(crate) fn operands_are_one_container(left: &Value, right: &Value) -> bool {
        match (left.view(), right.view()) {
            (ValueView::ContainerRef(x), ValueView::ContainerRef(y)) => {
                crate::gc::Gc::ptr_eq(&Self::value_cell_of(&x), &Self::value_cell_of(&y))
            }
            _ => crate::value::identity::container_identity_identical(left, right),
        }
    }

    pub(super) fn box_captured_lexicals(
        &mut self,
        code: &CompiledCode,
        cc: &Option<std::sync::Arc<CompiledCode>>,
    ) {
        let Some(cc) = cc else { return };
        self.cell_eval_captured_caller_lexicals(code, cc);
        // A dynamically registered method's body is compiled separately from
        // its Method literal, so the ordinary analysis cannot see that a
        // nested closure captures one of the method's own free variables. Give
        // that lexical a cell in the method frame before constructing the
        // nested closure, preserving its binding across the caller chain.
        let inherited_scalars: Vec<_> = if self
            .routine_stack()
            .last()
            .is_some_and(|frame| frame.is_method)
            && self
                .env()
                .capture_view()
                .get(&crate::symbol::well_known::declared_method_capture())
                .is_some_and(|value| value.as_int() == Some(2))
        {
            let capture_view = self.env().capture_view();
            cc.free_var_syms
                .iter()
                .filter(|sym| {
                    code.free_var_syms.contains(sym)
                        && sym.with_str(crate::env::is_plain_user_lexical)
                })
                .filter_map(|sym| {
                    capture_view
                        .get(sym)
                        .filter(|value| !value.is_container_ref())
                        .map(|value| (*sym, value.clone()))
                })
                .collect()
        } else {
            Vec::new()
        };
        for (sym, value) in inherited_scalars {
            self.env_mut().insert_sym(
                sym,
                Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(value))),
            );
        }
        // Box captured-and-mutated `$` scalar locals into a shared `ContainerRef`
        // cell so the closure observes mutations and siblings share one cell. Two
        // narrow triggers (deliberately NOT "every captured-mutated local" — that
        // broad form regressed perf and correctness, see #2749 / docs):
        //   (A) loop-body locals (`loop_local_vars`): per-iteration binding, the
        //       original lever-C path — kept byte-for-byte.
        //   (B) `needs_cell_locals`: locals captured by a child closure whose
        //       value ESCAPES the creating frame (escape analysis — stored,
        //       returned, or bound, not immediately invoked). These genuinely
        //       need a shared cell even in non-loop frames (e.g. a getter+setter
        //       factory, or a single `&f = sub {...}` assigned closure). The
        //       escape signal excludes the immediately-invoked closure
        //       (`lives-ok {...}` / `map {...}`, call args / control blocks),
        //       bounding boxing cost and avoiding the broad-boxing perf blowup.
        //   (D) Instance receivers of an element assignment: object subscript
        //       dispatch can replace the receiver in the closure's env overlay.
        //       Unlike an Array or Hash, that replacement is not intrinsically
        //       shared, so an immediately-called closure must retain the scalar
        //       container to write the result back to its creator.
        // Read-only loop captures are handled by `owned_captures` (value-freeze).
        // §1.3 (shadow slots only): a captured-and-mutated local whose name
        // occupies MORE THAN ONE slot (a genuine inner-block shadow under
        // `MUTSU_SHADOW_SLOTS`) must get a cell even when the closure does not
        // escape: the non-cell coherence path writes the mutation back BY NAME
        // (position = the outer slot), so a non-escaping closure over the inner
        // shadow would update the wrong slot (S06-advanced/wrap.t). With the
        // gate off `alloc_local` get-or-creates by name, so duplicates are
        // structurally impossible and this is byte-identical.
        // An own `@`/`%` the closure rebinds: its declaration gave it a
        // container cell (`needs_cell_captured_containers`); make that a
        // binding cell, so the closure's `@y := ...` reseats the binding this
        // frame's slot shares (ADR-12529 §3, slice 25). Scalars take the same
        // step in the loop below.
        if !code.rebound_slots.is_empty() && !cc.free_var_rebinds.is_empty() {
            self.bind_rebound_captured_containers(code, cc);
        }
        // `my $b := $n; my $f = { $b }`, and a sub or a method binds `$b`
        // again: the closure reads the new container.
        if !code.rebound_slots.is_empty() {
            // An `EVAL` in the closure can name them too.
            if cc.static_name_lookup {
                self.bind_rebound_code_variables_for_eval(code);
            }
            for (fv_i, sym) in cc.free_var_syms.iter().enumerate() {
                if let Some(idx) = self.resolve_capture_slot(
                    code,
                    &cc.free_var_parent_slots,
                    &cc.captures_own_declaration,
                    fv_i,
                    *sym,
                ) && code.rebound_slots.contains(&(idx as u32))
                    && self.locals[idx].is_container_ref()
                    && !sym.with_str(|s| s.starts_with(['@', '%', '&']))
                {
                    self.seat_rebound_slot(code, idx, *sym);
                }
            }
        }
        let dup_shadow_possible =
            crate::compiler::shadow_slots_active() && code.has_dup_named_locals;
        let has_mutated_instance_capture =
            cc.free_var_syms.iter().enumerate().any(|(fv_i, sym)| {
                code.captured_mutated_locals.contains(sym)
                    && self
                        .resolve_capture_slot(
                            code,
                            &cc.free_var_parent_slots,
                            &cc.captures_own_declaration,
                            fv_i,
                            *sym,
                        )
                        .is_some_and(|idx| {
                            matches!(self.locals[idx].view(), ValueView::Instance { .. })
                        })
            });
        // Trigger (E) is independent of `captured_mutated_locals` on purpose (see
        // `needs_cell_unvouched_locals`), so it must bypass the early return.
        let has_unvouched = !code.needs_cell_unvouched_locals.is_empty();
        // A `@`/`%` PARAMETER in the unvouched-container set has no declaration
        // store, so `box_decl_local_container_cell`'s usual delivery site
        // (`exec_set_local_op`) never runs for it — it reached neither half of
        // the dichotomy. Its cell is delivered here instead. Scoped to parameter
        // slots on purpose: an ordinary `my @a` still takes the decl site, so
        // the per-capture cost ADR-0039 measured (`@o.shift xx $_`) is unchanged.
        let has_unvouched_param_container =
            !code.needs_cell_captured_containers.is_empty() && !code.param_local_slots.is_empty();
        // (F) A parameter whose container a closure here hands out (`sub f($k is
        // copy) { -> { $k } }`): a `my` in its place is boxed at its declaration
        // (`needs_cell_ref_capture_slots`), which a parameter does not have.
        // So is a loop's `-> $k is copy`.
        let has_handed_out_param = !code.needs_cell_ref_capture_slots.is_empty()
            && !(code.param_locals.is_empty() && code.for_loop_param_syms.is_empty());
        if !has_unvouched
            && !has_handed_out_param
            && !has_unvouched_param_container
            && ((code.captured_mutated_locals.is_empty() && !has_mutated_instance_capture)
                || (self.topic_state.loop_local_vars.is_empty()
                    && code.needs_cell_locals.is_empty()
                    && !dup_shadow_possible
                    && !has_mutated_instance_capture))
        {
            return;
        }
        for (fv_i, sym) in cc.free_var_syms.iter().enumerate() {
            let captured_mutated = code.captured_mutated_locals.contains(sym);
            let needs_cell = code.needs_cell_locals.contains(sym);
            // (E) ADR-0055: an escaping capture the creating frame cannot vouch
            // for. Neither `authoritative_free_vars` (the vouch refused it) nor
            // `captured_mutated_locals` (the mutation analysis never saw the
            // write) protects it, so the closure's binding is only distinguishable
            // from a same-named caller lexical through a shared cell.
            let unvouched_escaping = has_unvouched
                && code.needs_cell_unvouched_locals.contains(sym)
                && !cc.authoritative_free_vars.contains(sym);
            // Resolve to an owned String instead of `with_str`: `with_str` holds
            // the global symbol table's READ lock across its closure, and the
            // checks below (`var_type_constraint`, env access) can intern a NEW
            // string — a same-thread read→write reacquire of the RwLock, which
            // deadlocks. (Surfaced by the MakeGather boxing path; the closure
            // creation ops share this code, so keep it lock-free for all.)
            let s = sym.resolve();
            // `@`/`%`/`&` are never boxed here. A container's cell — including
            // the escaping-captured one (`needs_cell_captured_containers`) —
            // is created at its DECLARATION site instead
            // (`box_decl_local_container_cell`, ADR-0039): a closure creation op
            // can run orders of magnitude more often than the declaration it
            // captures (`@o.shift xx $_` creates one thunk per repetition), so
            // per-capture boxing is the wrong site for a per-binding decision.
            // `&` is admitted for the unvouched-escaping case (E) only: unlike
            // `@`/`%` it has no decl-site container cell to fall back on, so
            // without this it has no defence at all (see
            // `needs_cell_unvouched_locals`).
            if s.starts_with('@') || s.starts_with('%') {
                // ... except a PARAMETER, which has no decl site either: deliver
                // its unvouched-container cell here (see the flag above).
                if has_unvouched_param_container
                    && code.needs_cell_captured_containers.contains(sym)
                    && !cc.authoritative_free_vars.contains(sym)
                    && let Some(idx) = self.resolve_capture_slot(
                        code,
                        &cc.free_var_parent_slots,
                        &cc.captures_own_declaration,
                        fv_i,
                        *sym,
                    )
                    && code.param_local_slots.contains(&(idx as u32))
                {
                    self.box_decl_local_container_cell(code, idx, true);
                }
                continue;
            }
            if s.starts_with('&') && !unvouched_escaping {
                continue;
            }
            let is_loop_local = self
                .topic_state
                .loop_local_vars
                .iter()
                .any(|set| set.contains(sym));
            // Emit-point slot (§1.3 slot bake, gated): the creator slot this
            // closure actually captures. Falls back to the rposition name
            // search (byte-identical with the gate off / for hand-built cc).
            let baked_idx = self.resolve_capture_slot(
                code,
                &cc.free_var_parent_slots,
                &cc.captures_own_declaration,
                fv_i,
                *sym,
            );
            // Shadow trigger (C): the captured slot is one of several
            // same-named slots — by-name writeback cannot disambiguate, so a
            // cell is required regardless of the escape analysis (see the
            // `dup_shadow_possible` gate above).
            let is_dup_shadow = dup_shadow_possible
                && baked_idx
                    .is_some_and(|b| code.dup_named_locals.get(b).copied().unwrap_or(false));
            let is_instance_capture = baked_idx
                .is_some_and(|idx| matches!(self.locals[idx].view(), ValueView::Instance { .. }));
            let handed_out = has_handed_out_param
                && (code.param_locals.contains(sym) || code.for_loop_param_syms.contains(sym))
                && baked_idx
                    .is_some_and(|b| code.needs_cell_ref_capture_slots.contains(&(b as u32)));
            if !captured_mutated && !unvouched_escaping && !handed_out {
                continue;
            }
            if !is_loop_local && !unvouched_escaping && !handed_out {
                // Non-loop escaping path (B), shadow path (C), or Instance
                // element-store path (D) only.
                if !needs_cell && !is_dup_shadow && !is_instance_capture {
                    continue;
                }
                // HISTORY: a type/`where`-constrained scalar used to be skipped
                // here, because the `ContainerRef` write-through bypassed the
                // constraint re-check at the assignment chokepoint, and because
                // a cell hid `cas`'s by-name target resolution
                // (roast/S17-lowlevel/cas.t does `cas` on a
                // `my LittleNodey $head` captured by a same-frame
                // `throws-like` block). Both halves closed independently:
                // ADR-0042 made the constraint a property of the CONTAINER, so
                // a write reaching the scalar through its cell re-checks it
                // (`my Str $s; my $t := $s; $t = 42` dies correctly), and
                // ADR-0062 anchored the atomic lane to the published value with
                // the root store as the lane's only authority. ADR-0055 slice 1
                // therefore RETIRED the skip: it was the last thing keeping a
                // captured-and-mutated class-typed scalar unboxed, which is
                // exactly the residue an overwrite-install cannot tolerate.
                // The exceptions the skip had accumulated (`Mu`, thread-escaping
                // closures, the native/builtin scalar value types — pins
                // `t/thread-shared-scalar-visibility.t` and `t/nqp-cbor-ops.t`)
                // are subsumed: everything is boxed now.
            }
            let Some(idx) = baked_idx else {
                continue;
            };
            // A lexical this frame REBINDS after the capture (`$a := 2`) needs
            // a binding cell: see `Self::wrap_in_binding_cell`.
            let rebound = code.rebound_slots.contains(&(idx as u32));
            // Already a shared cell -> a sibling closure (or earlier capture)
            // boxed it; reuse the same Arc.
            if self.locals[idx].is_container_ref() {
                if rebound && Self::binding_cell_of(&self.locals[idx]).is_none() {
                    let binding = wrap_in_binding_cell(self.locals[idx].clone());
                    self.locals[idx] = binding.clone();
                    self.env_mut().insert(s.clone(), binding);
                } else if !rebound
                    && Self::binding_chain_readonly_kind(&self.locals[idx]).is_none()
                    && let Some(kind) = self.source_readonly_kind(&s)
                {
                    // `my $z := $parameter`: the cell can be the container of
                    // another, writable variable, so the binding says it.
                    let binding = readonly_binding_of(self.locals[idx].clone(), kind);
                    self.locals[idx] = binding.clone();
                    self.env_mut().insert(s.clone(), binding);
                }
                continue;
            }
            // The name-keyed legacy atomic lane owns this binding's value right
            // now (an earlier `cas` was refused a cell and parked the value
            // there): promoting here would seed a cell from the stale slot and
            // fork the binding in two. Decline — see `legacy_atomic_lane_owns`.
            if self.legacy_atomic_lane_owns(s.trim_start_matches('$')) {
                continue;
            }
            let cur = &self.locals[idx];
            // Only box plain scalar containers. Reference types share already;
            // type objects / proxies must not be hidden behind a ContainerRef.
            // Seq/HyperSeq/RaceSeq/Slip are Arc-backed the same way Array/Hash
            // are Gc-backed, so the founding rationale ("reference-shared
            // already, left untouched", commit 5cedcfe60) applies to them
            // equally -- they were simply not in the original list (see
            // `news/2026-08/atomic-cell-shape-refusal-asymmetry-resolved.md`, resolved
            // by adding them here). Excluding them also removes the specific
            // hazard that ticket documented: a var whose value transitions
            // from a refused shape (Array) to a Seq mid-sequence (e.g. via
            // `flat`) no longer triggers a MID-SEQUENCE promotion here, so it
            // stays on one lane (the general shared_vars reconcile) for its
            // whole lifetime instead of switching mechanisms partway through.
            // EXCEPTION: the Any type object is the uninitialized-scalar seed
            // (PLAN 8.5 step 3) — box it exactly like the old Nil seed, so a
            // captured-then-reassigned lexical stays a shared cell
            // (t/then-captured-lexical-cross-thread.t).
            // ADR-0055 slice 1 (2026-08-28): `Package`, `Array` and `Hash` left
            // this list. A `$`-held Array/Hash and a Package (type object) in a
            // captured-and-mutated scalar were the other two unboxed residues;
            // under closure-wins (slice 2) an unboxed mutated capture is a
            // staleness bug, so the cell is mandatory. Note this boxes the `$`
            // SCALAR container, not the Array/Hash itself — `@a`/`%h` sigil
            // locals still take `box_decl_local_container_cell`.
            // A Sub is refused a cell on the ordinary paths, but NOT when it is
            // the unvouched-escaping case (E): there the cell is the only thing
            // distinguishing this binding from a same-named caller lexical, so
            // refusing it reopens the very hole the dichotomy exists to close.
            let refuse_sub = matches!(cur.view(), ValueView::Sub(..)) && !unvouched_escaping;
            if !cur.is_any_type_object()
                && (refuse_sub || matches!(cur.view(), ValueView::Proxy { .. }))
            {
                continue;
            }
            let container = cur.clone().into_container_ref();
            let container = self.cell_of_captured_local(Some(code), idx, &s, container);
            self.register_held_slot_cell_constraint(code, idx, &container, &s);
            self.mark_fresh_held_slot_cell_declared_untyped(code, idx, &container, &s);
            // The closure can hand a read-only variable (a parameter, `my $z :=
            // $parameter`) to a `:=`: what is bound to it asks the cell
            // (#25641).
            if let Some(kind) = self.source_readonly_kind(&s)
                && let ValueView::ContainerRef(cell) = container.view()
            {
                cell.set_binding_decision(Some(kind));
            }
            let container = if rebound {
                wrap_in_binding_cell(container)
            } else {
                container
            };
            self.locals[idx] = container.clone();
            self.env_mut().insert(s.clone(), container.clone());
            // Track C: if a thread is already running (shared_vars active) and a
            // stale plain snapshot of this name lives in `shared_vars` (seeded
            // by an earlier `start` before this local was boxed), replace it
            // with the cell. Otherwise the stale value, marked dirty, would be
            // written back over the cell by `sync_shared_vars_to_env` after the
            // next await — disconnecting the parent from the shared cell.
            // `set_shared_var` only updates entries that already exist, so this
            // is a no-op when the name was never snapshotted.
            //
            // EXCEPT for this frame's own PARAMETERS. `shared_vars` is keyed by
            // BARE NAME and is process-wide, so publishing there declares "this
            // cell is what the name means" for every thread and every frame. A
            // parameter is the opposite of that: a binding the caller creates
            // fresh on each invocation, whose name collides with unrelated
            // lexicals all over the program. Publishing one hijacked the
            // caller's own same-named lexical — `Cro::HTTP::Client.request`'s
            // `$url` parameter became the meaning of `$url` in the test script
            // that called it, so the second request's path was appended to the
            // caller's base URL and every later request 404'd on an accumulating
            // path. The cell itself is fine (it is per-invocation, and its env
            // mirror is a callee-local name the return merge drops); only this
            // name-keyed publication is not. Declining costs nothing beyond the
            // cross-thread liveness this lane provides for a *declared* lexical,
            // which a parameter never needed: it cannot have been snapshotted by
            // an earlier `start` before it existed.
            if self.threads.shared_vars_active && !code.param_locals.contains(sym) {
                loan_env!(self, set_shared_var(&s, container.clone()));
            }
        }
    }

    /// Box a captured container of a `supply` emitter before its
    /// captured environment is snapshotted. The emitter's body is a normal
    /// compiled closure, but its `whenever` bodies are stashed AST and are
    /// compiled later from the emitter's environment. A captured `@`/`%`
    /// parameter therefore cannot rely on the ordinary slot-read path: the
    /// later callback would otherwise resolve the name against the frame that
    /// happens to dispatch it. Keep the operation supply-specific because the
    /// general closure path deliberately boxes containers at declaration time,
    /// not once per closure creation.
    pub(super) fn box_supply_container_captures(
        &mut self,
        code: &CompiledCode,
        cc: &Option<std::sync::Arc<CompiledCode>>,
    ) {
        let Some(cc) = cc else { return };
        for (fv_i, sym) in cc.free_var_syms.iter().enumerate() {
            let name = sym.resolve();
            if !crate::env::is_plain_user_lexical(&name) || !name.starts_with(['@', '%']) {
                continue;
            }
            let Some(idx) = self.resolve_capture_slot(
                code,
                &cc.free_var_parent_slots,
                &cc.captures_own_declaration,
                fv_i,
                *sym,
            ) else {
                continue;
            };
            // Keep an existing cell when another emitter in the same supply
            // frame captures the binding; all callbacks must share that one
            // per-invocation binding.
            self.box_decl_local_container_cell(code, idx, false);
        }
    }
}

pub(super) fn resolve_closure_code(
    code: &CompiledCode,
    cc_idx: Option<u32>,
) -> Option<std::sync::Arc<CompiledCode>> {
    cc_idx.map(|i| code.closure_compiled_codes[i as usize].clone())
}

/// A plain Array or Hash: the shapes [`crate::runtime::Interpreter::capture_upvalues`] freezes
/// for a fixed `@`/`%` binding. A lazy list or a cell is excluded (a lazy
/// array's slot is rewritten when it reifies; a cell is frozen anyway).
// Cost: O(1).
fn is_frozen_container(value: &Value) -> bool {
    matches!(value.view(), ValueView::Array(..) | ValueView::Hash(_))
}

/// Wrap the container `container` (a `ContainerRef`) in a fresh binding
/// cell — see [`crate::runtime::Interpreter::binding_cell_of`].
/// Wrap the container `container` (a `ContainerRef`) in a fresh binding
/// cell — see [`crate::runtime::Interpreter::binding_cell_of`].
pub(crate) fn wrap_in_binding_cell(container: Value) -> Value {
    debug_assert!(container.is_container_ref());
    Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
        container,
    )))
}

/// A binding cell around `container` that refuses assignment for `kind`.
// Cost: O(1).
pub(super) fn readonly_binding_of(container: Value, kind: crate::ast::ReadonlyKind) -> Value {
    let binding = wrap_in_binding_cell(container);
    if let ValueView::ContainerRef(cell) = binding.view() {
        cell.set_binding_decision(Some(kind));
    }
    binding
}

/// The key filter of a filtered (non-reflective) capture: whether the entry
/// under `k` belongs in the captured env of a chunk whose free variables are
/// `free` and whose own parameters/locals are `own_locals`. It reads only the
/// key, which is what makes a tier's memoized system names
/// (`Tier::capture_sys`) shareable by every capture of that tier.
/// Shared by the closure capture and a named routine's code object
/// (`Interpreter::routine_code_object_env`).
#[inline]
pub(crate) fn capture_keeps(
    k: crate::symbol::Symbol,
    free: &rustc_hash::FxHashSet<crate::symbol::Symbol>,
    own_locals: &rustc_hash::FxHashSet<crate::symbol::Symbol>,
) -> bool {
    // One memoized flags word answers the string questions this filter
    // asks per key (see `symbol::flags`), instead of resolving the
    // symbol and re-scanning its bytes.
    let mut k = k;
    let mut flags = k.flags();
    // `__mutsu_type::<name>` is *shadow metadata*: it says what
    // `<name>` is constrained to, and nothing can observe it except
    // through a read or write of `<name>` itself. So it belongs in the
    // capture on exactly the same terms as its subject, and the rest of
    // this filter decides it by looking at that subject instead — the
    // same metadata-key unwrapping `CompiledCode::is_callee_local_sym`
    // already does for the return merge.
    //
    // Kept unconditionally (every one of them is a system name by the
    // plain-user-lexical test below) it rode along for every typed
    // lexical anywhere in the creating scope: 11 of the ~35 entries a
    // closure captured after a bare `use Test`, which scale with the
    // importer's scope exactly like the `__mutsu_callable_id::` markers
    // do (#7565).
    //
    // Deciding it by its subject rather than by "is it a free
    // variable" is what keeps a typed *dynamic* (`my Int $*x`) — a
    // system name that is captured without ever being a free
    // variable — constrained inside the closure.
    if flags & crate::symbol::flags::SHADOW_META != 0 {
        // `None` cannot happen (the flag is a pure string property of
        // the prefix), but keeping the key is the pre-#7565 behaviour.
        let Some(subject) = k.shadow_meta_subject() else {
            return true;
        };
        k = subject;
        flags = subject.flags();
    }
    // The unconditional, key-only rejects — see
    // `env_tier::capture_never_keeps`, which is the same verdict, asked
    // once per key SET rather than once per closure creation so that
    // `filtered_flat_capture` can skip these keys without visiting
    // them. It stays spelled out here as well, and this is deliberate:
    // both halves of the filter open by loading the key's flags word,
    // so a version that tested the memoized half separately paid that
    // load twice per key (#7565).
    if crate::env_tier::capture_never_keeps_resolved(k, flags) {
        return false;
    }
    // A plain user lexical is inherited only as an upvalue, so the
    // `own_locals` probe cannot change its verdict — and for the
    // overwhelming majority of closure literals `free` is empty, which
    // settles it with no probe at all. Split out rather than left to
    // the fused expression below because this is the *other* half of
    // what a wide import list puts in the creating scope (every
    // imported `&name`), and it is reached once per key per closure
    // creation.
    if flags & crate::symbol::flags::PLAIN_USER_LEXICAL != 0 {
        return !free.is_empty() && free.contains(&k);
    }
    // A system name is inherited unless this closure declares it
    // itself; `own_locals` is empty for every closure with no
    // parameters or `my` of its own.
    own_locals.is_empty() || !own_locals.contains(&k) || free.contains(&k)
}

/// The outer lexicals a method signature's declaration-time expressions
/// (defaults, `where` constraints) read. Most signatures have none, and then
/// no compiler is built: a kept lexical class re-captures its methods on every
/// entry of its declaring routine (#17639). What an `EVAL` in one of them may
/// name counts as read.
// Cost: O(p) for a signature without such expressions; otherwise a compile of
// each of them.
fn decl_time_signature_reads(param_defs: &[crate::ast::ParamDef]) -> Vec<Symbol> {
    if !crate::compiler::Compiler::has_decl_time_param_exprs(param_defs) {
        return Vec::new();
    }
    let mut reads = crate::compiler::Compiler::new().decl_time_param_free_var_syms(param_defs);
    reads.extend(crate::compiler::Compiler::param_chunk_eval_syms(param_defs));
    reads
}
