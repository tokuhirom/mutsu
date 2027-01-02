//! Callable signature/composition and interpreter state accessors:
//! `our`/`state`/once vars, wrap chains, method/multi/proto dispatch frames.
use crate::value::{FunctionDefHostExt};
use super::*;
use crate::meta_ns::MetaNs;
use crate::symbol::Symbol;

impl Interpreter {
    pub(crate) fn callable_signature(&self, callable: &Value) -> (Vec<String>, Vec<ParamDef>) {
        match callable.view() {
            ValueView::Mixin(inner, _) => self.callable_signature(inner),
            // `SubData` shares these behind an `Arc` (see `SubData::params`);
            // this accessor hands back an owned, caller-mutable pair.
            ValueView::Sub(data) => (data.params.to_vec(), data.param_defs.to_vec()),
            ValueView::Routine { package, name, is_regex: true, .. }
                if let Some(declared) = self
                    .types
                    .regex_routine_defs(package, name)
                    .or_else(|| self.resolve_token_defs(name.as_str()))
                    .and_then(|defs| defs.first().map(|def| def.param_defs.clone()))
                    // A `proto token` declares no parameters of its own here.
                    .or_else(|| Some(Vec::new().into())) =>
            {
                let defs = crate::runtime::methods_regex_routine::regex_routine_param_defs(&declared);
                (defs.iter().map(|def| def.name.clone()).collect(), defs)
            }
            ValueView::Routine { name, .. } => {
                if let Some(def) = self.resolve_function(name.as_str()) {
                    return (def.params.as_ref().clone(), def.param_defs.as_ref().clone());
                }
                if let Some(def) = self.resolve_proto_function(name.as_str()) {
                    return (def.params.as_ref().clone(), def.param_defs.as_ref().clone());
                }
                // A core routine or operator answers with Rakudo's own
                // signature; `params` has the positionals only, for the
                // callers that count them.
                if let Some(defs) = crate::builtins::rakudo_protos::core_param_defs(&name.resolve()) {
                    let params = defs
                        .iter()
                        .filter(|pd| !pd.slurpy)
                        .map(|pd| pd.name.clone())
                        .collect();
                    return (params, defs);
                }
                // `pair(Mu \key, Mu \value)` behind the proto `(Mu, Mu, *%)`.
                if name.as_str() == "pair" {
                    let value = || ParamDef {
                        required: true,
                        type_constraint: Some("Mu".to_string()),
                        ..ParamDef::type_only()
                    };
                    let nameds = ParamDef {
                        slurpy: true,
                        target: crate::ast::ParamTarget::Anonymous('%'),
                        ..ParamDef::blank(crate::ast::ANON_HASH_PARAM.to_string())
                    };
                    let defs = vec![value(), value(), nameds];
                    let params = defs.iter().map(|pd| pd.name.clone()).collect();
                    return (params, defs);
                }
                // rakudo makes the routine of a metaoperator of `|args`.
                if crate::runtime::undeclared_routines::takes_any_arguments(name.as_str()) {
                    let args = ParamDef {
                        slurpy: true,
                        sigilless: true,
                        ..ParamDef::blank("args".to_string())
                    };
                    return (Vec::new(), vec![args]);
                }
                if let Some(arity) = crate::runtime::accessors::inferred_operator_arity(name.as_str()) {
                    let params = (0..arity).map(|i| format!("arg{}", i)).collect();
                    return (params, Vec::new());
                }
                // Terms, which take nothing.
                if matches!(name.resolve().as_ref(), "rand" | "now" | "time") {
                    return (Vec::new(), Vec::new());
                }
                (vec!["arg0".to_string()], Vec::new())
            }
            _ => (vec!["arg0".to_string()], Vec::new()),
        }
    }

    pub(crate) fn infix_associativity(&self, full_name: &str) -> Option<String> {
        // Nothing declared an operator with a trait of its own.
        if self.dispatch.operator_assoc.is_empty() {
            return None;
        }
        let fq = crate::qualified::qualified(
            self.current_package_sym(),
            crate::qualified::known_symbol(full_name),
        );
        self.dispatch
            .operator_assoc
            .get(fq.as_str())
            .cloned()
            .or_else(|| self.dispatch.operator_assoc.get(full_name).cloned())
            .or_else(|| {
                let global = format!("GLOBAL::{}", full_name);
                self.dispatch.operator_assoc.get(&global).cloned()
            })
    }

    pub(crate) fn call_user_routine_direct(
        &mut self,
        full_name: &str,
        args: Vec<Value>,
    ) -> Result<Value, RuntimeError> {
        if let Some(def) = self.resolve_function_with_alias(full_name, &args, &CallSite::none())? {
            return self.call_routine_def(&def, args);
        }
        let env_name = format!("&{}", full_name);
        // (Read through the Scalar cell of a parse-time `BEGIN`'s copy of a
        // scope's `my &infix:<op>`, #20166.)
        if let Some(callable) = self.env.get(&env_name).map(Value::deref_container) {
            return self.eval_call_on_value(callable, args);
        }
        // Try stripping package prefix (e.g., "Main::foo" -> "foo")
        // when the function is in the current or GLOBAL package.
        if let Some((_, short_name)) = crate::qualified::split_qualified(Symbol::intern(full_name))
        {
            let short_name = short_name.as_str();
            if let Some(def) = self.resolve_function_with_alias(short_name, &args, &CallSite::none())? {
                return self.call_routine_def(&def, args);
            }
            let env_short = format!("&{}", short_name);
            if let Some(callable) = self.env.get(&env_short).cloned() {
                return self.eval_call_on_value(callable, args);
            }
        }
        // `[[&pair]] 1, 2`: a core routine is in no registry.
        if Self::is_builtin_routine_name(full_name) {
            return self.call_function(full_name, args);
        }
        let suggestions = self.types.suggest_routine_names(full_name);
        Err(RuntimeError::undeclared_routine_symbols(
            full_name,
            format!("Unknown function: {}", full_name),
            suggestions,
        ))
    }

    // Cost: O(p + r), p = right-hand parameters, r = left-hand return-type spelling.
    pub(crate) fn compose_callables(&self, left: Value, right: Value) -> Value {
        use std::sync::atomic::{AtomicU64, Ordering};

        static COMPOSE_ID: AtomicU64 = AtomicU64::new(1_000_000);
        let id = COMPOSE_ID.fetch_add(1, Ordering::Relaxed);

        let (mut params, param_defs) = self.callable_signature(&right);
        if params.is_empty() {
            if !param_defs.is_empty() {
                params = param_defs.iter().map(|pd| pd.name.clone()).collect();
            } else {
                params = vec!["arg0".to_string()];
            }
        }

        // `.count` of a routine with a slurpy is `Inf`, a Num.
        let slurps = param_defs
            .iter()
            .any(|pd| crate::value::signature::is_capture_param(pd) || pd.slurpy && pd.name.starts_with('@'));
        let count = if slurps { "Num" } else { "Int" };
        let left_return_type = self.callable_return_type(&left);
        let mut env = crate::env::Env::new();
        env.insert("__mutsu_compose_left".to_string(), left);
        env.insert("__mutsu_compose_right".to_string(), right);
        env.insert(
            "__mutsu_callable_type".to_string(),
            Value::str("Block".to_string()),
        );
        if let Some(rt) = &left_return_type {
            env.insert("__mutsu_return_type".to_string(), Value::str(rt.clone()));
        }

        let composed = Value::make_sub_with_id(
            crate::sym!(""),
            crate::sym!(""),
            params,
            param_defs,
            Vec::new(),
            false,
            env,
            id,
        );
        // Rakudo models a composition as a Block with a FakeSignature role.
        // Its exposed signature accepts a capture; arity and count still come
        // from the right operand's actual call parameters.
        let role_name = format!(
            "FakeSignature[Int,{count},{}]",
            left_return_type.as_deref().unwrap_or("Mu")
        );
        let signature = crate::value::signature::make_signature_value_with_owner(
            crate::value::signature::SigInfo {
                params: vec![crate::value::signature::SigParam {
                    name: "args".to_string(),
                    is_capture: true,
                    multi_invocant: true,
                    sigil: '$',
                    ..Default::default()
                }],
                ..Default::default()
            },
            None,
            Some(self),
        );
        let mut overrides = crate::value::ValueMap::default();
        overrides.insert(MetaNs::Role.owned_key_for_str(&role_name), Value::TRUE);
        overrides.insert("signature".to_string(), signature);
        Value::mixin(composed, overrides)
    }

    pub(crate) fn env_mut(&mut self) -> &mut Env {
        &mut self.env
    }

    /// Recursively collect every `needs_cell_escaping_our_sub` name from `code` and
    /// its nested closure codes into `escaping_our_lexical_names`. Called once at
    /// program start so the set is populated before any block runs.
    pub(crate) fn collect_escaping_our_lexical_names(
        &mut self,
        code: &crate::opcode::CompiledCode,
    ) {
        for sym in &code.needs_cell_escaping_our_sub {
            crate::runtime::cow_table_mut(&mut self.lexicals.escaping_our_lexical_names)
                .insert(sym.resolve());
        }
        for sym in &code.escaping_our_env_params {
            crate::runtime::cow_table_mut(&mut self.lexicals.escaping_our_lexical_names)
                .insert(sym.resolve());
            crate::runtime::cow_table_mut(&mut self.lexicals.escaping_our_env_param_names)
                .insert(sym.resolve());
        }
        for nested in &code.closure_compiled_codes {
            self.collect_escaping_our_lexical_names(nested);
        }
    }


    /// Resolve a free-variable read of a block lexical captured by an `our`-scoped
    /// named sub (`escaping_our_lexical_names`). Returns:
    ///   * `Some(cell)` — the persisted shared cell, once the declaring block has
    ///     run and recorded it (`escaped_our_lexical_cells`).
    ///   * `Some(Nil)`  — when the name IS such a capture but no cell is recorded
    ///     yet (a call BEFORE the block runs). This deliberately SHORT-CIRCUITS the
    ///     normal env lookup so an unrelated leaked `env` value from a sibling block
    ///     cannot shadow the (still-undefined) captured lexical.
    ///   * `None`       — not an escaping-our capture (the running sub's
    ///     declaration recorded none of that name), or read outside any routine
    ///     (a bare top-level reference must not see the closure's private lexical):
    ///     the caller resolves normally.
    // Cost: O(1) once the sub's declaration was reached; before that, O(n), n =
    // the recorded subs.
    pub(crate) fn escaping_our_read(&self, name: &str) -> Option<Value> {
        if self.lexicals.escaping_our_lexical_names.is_empty()
            || self.routine_stack.is_empty()
            || crate::qualified::is_qualified_str(name)
        {
            return None;
        }
        let listed = self.lexicals.escaping_our_lexical_names.contains(name);
        if !listed && self.lexicals.unreached_block_variables.is_empty() {
            return None;
        }
        // A closure of the sub that holds the variable of an inner block.
        if self.frame_held_cell(crate::qualified::known_symbol(name)).is_some() {
            return None;
        }
        // The unit of an `EVAL` in the sub means the sub's own variable, where
        // it has one.
        let sym = Symbol::intern(name);
        if self.running_code_routine_scoped(name, Some(sym))
            && self
                .running_code()
                .is_some_and(|code| !code.means_block_in_package_body(sym))
        {
            return None;
        }
        let routine = self.running_escaped_our_sub()?;
        let ahead = self.lexicals.unreached_block_variables.get(&routine);
        if let Some(block) = ahead
            && !block.reached.load(std::sync::atomic::Ordering::Acquire)
            && let Some(empty) = block.cells.get(name)
        {
            return Some(empty.clone());
        }
        if !listed {
            return None;
        }
        match self.lexicals.escaped_our_lexical_cells.get(&routine) {
            Some(cells) => {
                let held = cells.get(name)?;
                Some(self.own_package_our(name).unwrap_or_else(|| held.clone()))
            }
            // Reached by another thread: the sub has the variables itself.
            None if ahead.is_some() => None,
            // Not reached yet. A same-named sub of another package, which
            // lost no variable, never will be: it reads its own scope.
            None => self
                .lexicals
                .escaped_our_sub_names
                .iter()
                .filter(|(sub, _)| {
                    crate::qualified::last_segment(Symbol::intern(sub)) == routine.1
                })
                .any(|(_, owners)| owners.iter().any(|owner| owner.0 == routine.0))
                .then_some(Value::NIL),
        }
    }

    /// The container of the `our` variable `name` of the running package when the
    /// running code means that one, and not the `my` further out that a
    /// registration ahead of the package's body found.
    // Cost: O(m), m = the names `CompiledCode::our_over_my` lists (none for most
    // units).
    fn own_package_our(&self, name: &str) -> Option<Value> {
        let code = self
            .running_code()
            .filter(|code| !code.our_over_my.is_empty())?;
        let sym = Symbol::intern(name);
        if !code.our_over_my.contains(&sym) {
            return None;
        }
        self.get_our_var_sym(crate::qualified::qualified_var(
            self.current_package_sym(),
            sym,
        ))
    }

    /// The package and name of the innermost NAMED routine frame when it is one
    /// of the `our`-scoped subs of `RegisterSub` (`escaped_our_sub_names`). Anonymous
    /// block/closure frames (`<pointy-block>`, `<anon>`, empty names) are
    /// transparent — a nested `if`/bare block inside the sub still counts.
    /// Gates the escaped-cell resolution so a plain `my sub` that merely
    /// shares a captured variable's name — called while its declaring block is
    /// still live — keeps resolving through its own env capture instead of the
    /// escaped sub's persisted cell. Note: an escaped sub reached through a
    /// code var (`&OUR::f()`) is pushed as a *block* frame with its real name,
    /// so the walk keys on the NAME, not `is_block`.
    // Cost: O(d), d = anonymous frames above the routine's.
    fn running_escaped_our_sub(&self) -> Option<(Symbol, Symbol)> {
        for frame in self.routine_stack.iter().rev() {
            let name = frame.name.as_str();
            let last = crate::qualified::last_segment(frame.name);
            let running = (frame.package, frame.def_file);
            let known = &self.lexicals.escaped_our_sub_names;
            if known
                .get(name)
                .or_else(|| known.get(last.as_str()))
                .is_some_and(|subs| {
                    subs.iter()
                        .any(|owner| !crate::vm::foreign_owner(*owner, running))
                })
            {
                return Some((frame.package, last));
            }
            // A real (named) routine that is NOT an escaped our sub: its own
            // captures win — stop walking.
            if !name.is_empty() && !name.starts_with('<') {
                return None;
            }
            // A called block written in the mainline of a unit, handed to the
            // sub: it lies outside the sub.
            if frame.is_block && frame.callable_id != 0 && frame.outer_id == 0 {
                return None;
            }
        }
        None
    }

    /// Resolve a bare-name WRITE (`$a = v`, `$a++`, `$a += v`) of a block
    /// lexical captured by an escaped `our` sub through its persisted shared
    /// cell. Consulted FIRST in the write chains, mirroring the read side
    /// (`escaping_our_read` short-circuits the env lookup): the shared env may
    /// hold a stale leaked value for the name (e.g. `sync_env_from_locals`
    /// flushing the declaring block's dead top-level slot as Nil), which would
    /// otherwise absorb the write into a plain env copy the next read (which
    /// resolves through the cell) never sees.
    ///
    /// Returns the `ContainerRef` cell only when one is actually recorded (and
    /// `name` is neither a local nor an upvalue of `code`), so unrelated
    /// same-named locals/captures and pre-block calls stay untouched. A plain
    /// `my sub` sharing the variable name is called while its declaring block
    /// is live, so its captured `$a` is an upvalue/local and is excluded here.
    pub(crate) fn escaping_our_write_cell(
        &self,
        code: &crate::opcode::CompiledCode,
        name: &str,
    ) -> Option<Value> {
        if self.lexicals.escaping_our_lexical_names.is_empty() {
            return None;
        }
        // A local of the name that is also a free variable belongs to an inner
        // block (`{ my $n = 5 }; $n = 7`): an access by name means the other.
        let sym = crate::qualified::known_symbol(name);
        if (code.locals.iter().any(|n| n == name) && !code.free_var_syms.contains(&sym))
            || code.upvalue_syms.contains(&sym)
        {
            return None;
        }
        // Only intercept when a real persisted cell exists (a `ContainerRef`);
        // `escaping_our_read` otherwise yields `Nil` (pre-block call), which must
        // fall through to the normal env chain untouched.
        self.escaping_our_read(name)
            .filter(|v| v.is_container_ref())
    }

    /// The cell of the variable `sym` the running closure holds as its own
    /// capture (`frame_authoritative`): a look-up by name could find another
    /// variable of the name. A sigil-less name that is bound to a value has no
    /// cell: the value is what it means.
    // Cost: O(a), a = the closure's vouched names (usually 0).
    pub(crate) fn frame_held_cell(&self, sym: Symbol) -> Option<Value> {
        if !self.frame_authoritative.contains(&sym) {
            return None;
        }
        self.env
            .get_sym(sym)
            .filter(|held| {
                held.is_container_ref()
                    || !held.is_nil() && crate::term_names::term_spelling(sym.as_str()).is_some()
            })
            .cloned()
    }

    /// Whether [`Self::frame_held_cell`] answers for `name`.
    // Cost: as `frame_held_cell`.
    pub(crate) fn frame_holds_cell(&self, name: &str, sym: Option<Symbol>) -> bool {
        !self.frame_authoritative.is_empty()
            && self
                .frame_held_cell(sym.unwrap_or_else(|| crate::qualified::known_symbol(name)))
                .is_some()
    }

    /// Whether routine `data` has an active (non-empty) wrap chain.
    // Cost: O(1).
    pub(crate) fn has_wrap_chain(&self, data: &crate::value::SubData) -> bool {
        crate::value::RoutineCell::any_wrapped() && self.wrap_cell_of(data).has_wrappers()
    }


    /// The wrapped routine a call spelled `name` runs, if it is wrapped
    /// (ADR-20889 W1): the chain lives on the routine the call reaches, so
    /// this finds that routine as the call would -- the lexical `&name` in
    /// scope, else the registered routine `name` resolves to (a qualified
    /// `Pkg::a` included), else a routine reached by name only (a native
    /// routine wrapped through its forwarding `Sub`) -- and answers it when
    /// its cell holds wrappers.
    // Cost: O(1) when nothing was wrapped; one env probe and one function
    // resolution otherwise.
    pub(crate) fn wrapped_sub_for_call(&self, name: &str) -> Option<Value> {
        if !self.wrap_probe_reaches_routine(name) {
            return None;
        }
        self.wrapped_sub_for_call_with(name, |interp| interp.resolve_function(name))
    }

    /// [`Self::wrapped_sub_for_call`] past its gate, with `resolve` standing
    /// in for `resolve_function(name)`.
    // Cost: as [`Self::wrapped_sub_for_call`], with `resolve`'s cost for the
    // function resolution.
    fn wrapped_sub_for_call_with(
        &self,
        name: &str,
        resolve: impl FnOnce(&Self) -> Option<Arc<FunctionDef>>,
    ) -> Option<Value> {
        // The registered routine `name` resolves to is the one the call
        // reaches; a lexical `&name` binding only when nothing is registered
        // (`my &f = ...`, a code parameter). A closure clone of a scope
        // routine registers on each entry with a cell of its own.
        let kept = self.dispatch.wraps.read().handle_routines.get(name).cloned();
        let kept = kept.filter(|kept| {
            matches!(Self::unwrap_callable_mixin(kept.clone()).view(),
                ValueView::Sub(data) if data.routine_cell.has_wrappers())
        });
        // A routine of the program that hides a wrapped core one is another
        // routine.
        if kept.is_some() && !Self::is_builtin_function(name) {
            return kept;
        }
        let def = resolve(self);
        if kept.is_some() && (def.is_none() || self.has_multi_candidates_unindexed(name)) {
            return kept;
        }
        if let Some(def) = def {
            return def
                .routine_cell()
                .has_wrappers()
                .then(|| self.wrapped_routine_call_target(&def));
        }
        // A multi family's chain is on its family cell, which the family's
        // dispatcher carries.
        if self.dispatch.wraps.read().wrapped_family(name) {
            let family = self.resolve_code_var(name);
            if let ValueView::Sub(data) = Self::unwrap_callable_mixin(family.clone()).view()
                && data.env.contains_key("__mutsu_multi_dispatch_name")
            {
                // A wrapped candidate (`&name.candidates[0].wrap`) runs its
                // chain when the dispatcher calls it (#21058).
                let candidate_wrapped = Self::captured_dispatch_candidates(&data)
                    .is_some_and(|cands| Self::captured_candidate_wrapped(&cands));
                return (self.has_wrap_chain(&data) || candidate_wrapped).then_some(family);
            }
        }
        if let Some(local) = self.env.get(&format!("&{name}"))
            && let ValueView::Sub(data) = Self::unwrap_callable_mixin(local.clone()).view()
            && crate::runtime::dispatch_state::handle_routine_name(&data).is_none()
        {
            return self.has_wrap_chain(&data).then(|| local.clone());
        }
        None
    }





    /// The wrapped form of the core routine a `Routine` value of `package`
    /// and `name` stands for, if a program wrapped it. A core routine has no
    /// registration of its own, so its chain is kept by name.
    // Cost: O(1), a filter probe and one table probe once anything is wrapped.
    pub(crate) fn wrapped_core_routine(&self, package: Symbol, name: Symbol) -> Option<Value> {
        if !crate::value::RoutineCell::any_wrapped()
            || !crate::qualified::is_global_package(package)
        {
            return None;
        }
        let wraps = self.dispatch.wraps.read();
        let kept = wraps.handle_routines.get(name.as_str())?;
        match Self::unwrap_callable_mixin(kept.clone()).view() {
            ValueView::Sub(data) if data.routine_cell.has_wrappers() => Some(kept.clone()),
            _ => None,
        }
    }

    /// Whether the routine a call spelled `name` reaches currently carries a
    /// wrapper.
    // Cost: as [`Self::wrapped_sub_for_call`].
    pub(crate) fn routine_is_wrapped(&self, name: &str) -> bool {
        self.wrapped_sub_for_call(name).is_some()
    }

    /// Whether [`Self::wrapped_sub_for_call`] has to find the routine `name`
    /// reaches: a routine or a multi family of that name was wrapped once.
    // Cost: O(1) expected: a filter probe, then one intern and two set probes
    // for a name the filter lets through.
    fn wrap_probe_reaches_routine(&self, name: &str) -> bool {
        if !crate::value::RoutineCell::any_wrapped() {
            return false;
        }
        if !super::wrap_tables::wrap_probe_name_may_match(name) {
            return false;
        }
        let wraps = self.dispatch.wraps.read();
        if wraps.wrapped_family(name) {
            return true;
        }
        // A name never interned was never wrapped. A bare name is its
        // own short name; only a qualified one is split.
        let short = if name.as_bytes().contains(&b':') {
            Some(crate::qualified::last_segment(Symbol::intern(name)))
        } else {
            Symbol::lookup(name)
        };
        short.is_some_and(|short| wraps.wrapped_names.contains(&short))
    }

    /// [`Self::wrapped_sub_for_call`] for a caller holding `&mut self`: when
    /// the probe has to resolve `name`, it first fills the multi-candidate
    /// memo for the name, which the `&self` resolution only reads. Without
    /// it a call of a `$!do`-bound native routine re-walked the family on
    /// every call, twice per call through the TRIR door and the general
    /// path (#22667).
    // Cost: as [`Self::wrapped_sub_for_call`], with the candidate walk paid
    // once per functions-map generation instead of once per call.
    pub(crate) fn wrapped_sub_for_call_mut(&mut self, name: &str) -> Option<Value> {
        if !self.wrap_probe_reaches_routine(name) {
            return None;
        }
        if crate::qualified::is_qualified_str(name) || self.has_multi_candidates(name) {
            return self.wrapped_sub_for_call_with(name, |interp| interp.resolve_function(name));
        }
        let def = self.wrap_probe_resolve_memoized(name);
        self.wrapped_sub_for_call_with(name, |_| def)
    }

    /// `resolve_function(name)` for a bare name with no `multi` candidate in
    /// scope, memoized under the plain-routine key when that key decides the
    /// answer (`wrap_probe_answer_is_keyed`). A `$!do`-bound native routine
    /// reached this resolution on every call, twice (#22667).
    // Cost: O(1) expected on a memo hit; `resolve_function` otherwise.
    fn wrap_probe_resolve_memoized(&mut self, name: &str) -> Option<Arc<FunctionDef>> {
        // A compunit-scoped name's key carries the executing units, so its
        // answer is keyed as fully as any other's.
        let frame_package = self.routine_stack().last().map(|frame| frame.package);
        let executing_units = (
            self.executing_unit_sym(),
            self.executing_unit_sym_for_module_load(),
        );
        let key = self
            .plain_fn_resolve_key(name)
            .map(|key| (key, frame_package, executing_units));
        if let Some(key) = &key
            && let Some(def) = self.caches.wrap_probe_def_memo.get(self.caches.fn_resolve_gen, key)
        {
            return Some(def.clone());
        }
        let def = self.resolve_function(name)?;
        if let Some(key) = key
            && self.wrap_probe_answer_is_keyed(name, &key.0, &def)
        {
            let generation = self.caches.fn_resolve_gen;
            self.caches.wrap_probe_def_memo.insert(generation, key, def.clone());
        }
        Some(def)
    }

    /// Whether `def`, the routine `name` resolved to, is decided by `key`
    /// together with the frame package and executing units the wrap probe
    /// memo adds to it: a compunit-private routine, or the executing
    /// package's routine that hides one, when it is the routine resolved; a
    /// package routine when no loaded module owns an export of `name` and
    /// its visibility does not rest on the frame env or the name is not
    /// compunit-scoped.
    // Cost: O(m) in the modules owning exports, plus the compunit-private
    // probes and one visibility read. Only a memo miss pays it.
    fn wrap_probe_answer_is_keyed(
        &self,
        name: &str,
        key: &super::plain_fn_resolve_memo::PlainFnResolveKey,
        def: &Arc<FunctionDef>,
    ) -> bool {
        // The executing package's own routine over a compunit-private one
        // reads the frame's package too, which the memo's key adds; its
        // private routine comes from the current unit, or from the frame's
        // when the key carries the executing units.
        if let Some(own) = self.own_package_routine_over_unit_private(name, key.0) {
            return Arc::ptr_eq(&own, def);
        }
        if let Some(private) = self.unit_private_routine(name) {
            return Arc::ptr_eq(&private, def);
        }
        // A package routine. When a loaded module owns an export of this
        // name, the answer may instead have come from the owned-export
        // probe, which reads the frame's invocant.
        !self
            .module
            .world
            .module_owned_exports
            .read()
            .values()
            .any(|owned| owned.contains_key(name))
            && (key.5.is_none()
                || self.module_routine_visible_statically(crate::qualified::qualified(
                    def.package,
                    key.0,
                )))
    }

    /// [`Self::routine_is_wrapped`] through [`Self::wrapped_sub_for_call_mut`].
    // Cost: as [`Self::wrapped_sub_for_call_mut`].
    pub(crate) fn routine_is_wrapped_mut(&mut self, name: &str) -> bool {
        self.wrapped_sub_for_call_mut(name).is_some()
    }

    /// A package variable by its qualified key. A key of a package not
    /// merged here reads the unmerged-package store (#13942).
    ///
    /// The store is read under the key itself or under its unmerged-store
    /// spelling; when it holds neither, the answer is `None` whichever the
    /// visibility gate picks, so the gate -- which can build `GLOBAL`'s whole
    /// stash (`module_name_hidden_here`) -- is not run for a miss. A bareword
    /// probing `Pkg::name` for every running package hit that per read
    /// (App::Moneymoor, #17265).
    // Cost: O(1) amortized for a key the store holds, or whose unqualified part
    // it never held (one intern and one index probe); otherwise
    // `unmerged_our_var_key`'s / `lexical_package_key`'s.
    pub(crate) fn get_our_var(&self, key: &str) -> Option<Value> {
        self.get_our_var_keyed(key, None)
    }

    /// [`Self::get_our_var`] for a caller that already holds the key's
    /// interned form: the miss path's index probe uses it instead of
    /// interning the text again.
    // Cost: as `get_our_var`, without the intern.
    pub(crate) fn get_our_var_sym(&self, key: Symbol) -> Option<Value> {
        self.get_our_var_keyed(key.as_str(), Some(key))
    }

    // Cost: as `get_our_var`; `key_sym` saves the miss path's intern.
    fn get_our_var_keyed(&self, key: &str, key_sym: Option<Symbol>) -> Option<Value> {
        // The common case first: the key is stored as spelled and is not
        // redirected.
        {
            let table = self.lexicals.our_table();
            if let Some(value) = table.get(key) {
                let redirected = self
                    .lexical_key_over_global(key)
                    .or_else(|| self.unmerged_our_var_key(key));
                return match redirected {
                    None => Some(value.clone()),
                    Some(redirected) => table.get(redirected.as_str()).cloned(),
                };
            }
        }
        self.our_var_store_key(key, key_sym)
            .and_then(|real| self.lexicals.our_table().get(real.as_deref().unwrap_or(key)).cloned())
    }

    /// Whether [`Self::get_our_var`] finds `key`.
    // Cost: as `get_our_var`.
    pub(crate) fn has_our_var(&self, key: &str) -> bool {
        if self.lexicals.our_table().contains_key(key) {
            return match self.unmerged_our_var_key(key) {
                None => true,
                Some(redirected) => self.lexicals.our_table().contains_key(redirected.as_str()),
            };
        }
        self.our_var_store_key(key, None)
            .is_some_and(|real| self.lexicals.our_table().contains_key(real.as_deref().unwrap_or(key)))
    }

    /// Whether the package store holds the term `name`: not an `our $name`,
    /// whose key is spelled the same (#24732). The check before a unit runs
    /// leaves out the unit's own variables (`unit_variables`), whose entries it
    /// may find made but not marked.
    // Cost: as `has_our_var`.
    pub(crate) fn has_our_term(&self, name: &str) -> bool {
        self.has_our_var(name)
            && !Symbol::lookup(name).is_some_and(|sym| self.lexicals.our_table().is_scalar_key(sym))
    }

    /// The store spelling [`Self::get_our_var`] reads `key` under: `Some(None)`
    /// for `key` itself, `Some(Some(real))` for a redirect, `None` for a key
    /// that cannot be stored.
    // Cost: see `get_our_var`.
    fn our_var_store_key(&self, key: &str, key_sym: Option<Symbol>) -> Option<Option<String>> {
        if !self.lexicals.our_table().contains_key(key) {
            // Every key the store holds put its unqualified part (`<sigil>` +
            // the segment after the last `::`) into the append-only
            // unqualified index, and both redirects below -- the
            // unmerged-store spelling and a lexical package's storage-name
            // member -- keep the key's unqualified part. So a key whose
            // unqualified part was never stored misses all three lookups;
            // answering that from the index skips the redirects' interning,
            // splitting and env probes (~2.9k instructions per miss; term
            // probes such as `\Real` walk a package chain of them per type
            // check, App::Moneymoor).
            let key_sym = key_sym.unwrap_or_else(|| Symbol::intern(key));
            if !self
                .lexicals.our_table()
                .has_unqualified(crate::qualified::unqualified_part(key_sym))
            {
                return None;
            }
            if let Some(global) = self.global_key_beside_lexical(key) {
                return Some(Some(global.as_str().to_string()));
            }
            if crate::qualified::is_qualified(key_sym) && self.unmerged_store_entry_exists(key_sym)
            {
                return Some(
                    self.unmerged_our_var_key(key)
                        .map(|redirected| redirected.as_str().to_string()),
                );
            }
            // `tmp::Foo` of a lexical package: its declaration's own member
            // (#17449).
            return crate::qualified::is_qualified(key_sym)
                .then(|| self.lexical_package_key(key))
                .flatten()
                .map(|real| Some(real.as_str().to_string()));
        }
        Some(
            self.lexical_key_over_global(key)
                .or_else(|| self.unmerged_our_var_key(key))
                .map(|redirected| redirected.as_str().to_string()),
        )
    }

    /// The store spelling a mutation of `key` lands on (the redirects of
    /// [`Self::get_our_var`]), when the store holds it.
    // Cost: see `get_our_var`.
    pub(crate) fn our_var_mut_key<'k>(&self, key: &'k str) -> Option<&'k str> {
        if let Some(global) = self.global_key_beside_lexical(key) {
            return self
                .lexicals
                .our_table()
                .contains_key(global.as_str())
                .then_some(global.as_str());
        }
        if let Some(own) = self.lexical_key_over_global(key) {
            return self
                .lexicals
                .our_table()
                .contains_key(own.as_str())
                .then_some(own.as_str());
        }
        let stored = self.lexicals.our_table().contains_key(key);
        if stored && self.unmerged_our_var_key(key).is_none() {
            return Some(key);
        }
        if !stored
            && crate::qualified::is_qualified_str(key)
            && let Some(real) = self.lexical_package_key(key)
            && self.lexicals.our_table().contains_key(real.as_str())
        {
            return Some(real.as_str());
        }
        let real = match self.unmerged_our_var_key(key) {
            Some(redirected) => redirected.as_str(),
            None => key,
        };
        self.lexicals.our_table().contains_key(real).then_some(real)
    }

    /// The in-place mutation root of the stored `our` variable `key` (see
    /// [`crate::runtime::lexical_state::LexicalState::our_var_pinned_root`]): a package's `our @a`/`our %h` is
    /// mutated in place through its stored container, not replaced.
    // Cost: see `our_var_mut_key` and `our_var_pinned_root`.
    pub(crate) fn get_our_var_mut(&mut self, key: &str) -> Option<&mut Value> {
        let real = self.our_var_mut_key(key)?;
        self.lexicals.our_var_pinned_root(real)
    }


    pub(crate) fn set_our_var(&mut self, key: String, value: Value) {
        if let Some(global) = self.global_key_beside_lexical(&key) {
            self.set_our_var_exact(global.as_str().to_string(), value);
            return;
        }
        if let Some(own) = self.lexical_key_over_global(&key) {
            self.set_our_var_exact(own.as_str().to_string(), value);
            return;
        }
        let key = match self.unmerged_our_var_key(&key) {
            Some(redirected) => redirected.as_str().to_string(),
            None if !self.lexicals.our_table().contains_key(&key)
                && crate::qualified::is_qualified_str(&key) =>
            {
                // `$X::v = ...` of a lexical package writes its declaration's
                // own member (#17449).
                match self.lexical_package_key(&key) {
                    Some(real) => real.as_str().to_string(),
                    None => key,
                }
            }
            None => key,
        };
        self.set_our_var_exact(key, value);
    }

    /// [`Self::set_our_var`] under `key` as given, without the unmerged-package
    /// redirect: for a write made THROUGH a stash object, which names its
    /// package's own store whichever unit the writing code belongs to
    /// (`sub bind($WHO) { $WHO<k> := ... }` called on a `my package`'s stash
    /// of another unit).
    pub(crate) fn set_our_var_exact(&mut self, key: String, value: Value) {
        self.our_table_insert(key, value);
    }









    /// Drop a `state` variable's stored value so the next `StateVarInit`
    /// re-runs its initializer. Used when a loop statement is re-entered:
    /// each execution of the statement is a fresh clone of its body block
    /// (Raku clones a block each time its enclosing block runs), so `state`
    /// declarations inside the body re-initialize.
    ///
    /// The cross-thread cell (`get_or_init_shared_state_cell`) must go too.
    /// Once any thread has been spawned, `StateVarInit` resolves the variable
    /// through that cell and ignores the local store entirely, so dropping only
    /// the local entry left the reset a silent no-op: a loop-body `state` kept
    /// counting up across later executions of its enclosing statement — Cro's
    /// `Cro.compose` recursed on a `state $split` that never restarted at 1 and
    /// blew the stack once a `Cro::Service.start` had run.
    pub(crate) fn remove_state_var(&mut self, key: crate::state_scope::StateKey) {
        self.lexicals.state_vars.remove(&key);
        self.threads
            .shared_vars
            .remove(&Self::shared_state_cell_key(key));
    }

    /// Reconstruct the pre-rekey display string for a `crate::state_scope::StateKey`
    /// state key — `{base}#c{id}` when scoped to a closure clone, else the bare
    /// base key. Only the cross-thread cell-key derivation
    /// (`normalize_state_key`) still needs a string; the store itself and every
    /// hot-path read/write use the Copy tuple directly.
    pub(crate) fn state_key_display(key: crate::state_scope::StateKey) -> String {
        match key.1 {
            Some(crate::state_scope::StateScopeId::Routine(id)) => format!("{}#r{}", key.0.as_str(), id),
            Some(crate::state_scope::StateScopeId::Block(id)) => format!("{}#c{}", key.0.as_str(), id),
            Some(crate::state_scope::StateScopeId::Invocation(id)) => format!("{}#i{}", key.0.as_str(), id),
            Some(crate::state_scope::StateScopeId::Type(id)) => format!("{}#t{}", key.0.as_str(), id),
            None => key.0.as_str().to_string(),
        }
    }

    /// Whether `text` is [`Self::state_key_display`] of `key`, answered without
    /// building the display string.
    // Cost: O(l), l = length of `text`.
    pub(crate) fn state_key_display_is(key: crate::state_scope::StateKey, text: &str) -> bool {
        use crate::state_scope::StateScopeId;
        let (marker, id) = match key.1 {
            None => return text == key.0.as_str(),
            Some(StateScopeId::Routine(id)) => ('r', id),
            Some(StateScopeId::Block(id)) => ('c', id),
            Some(StateScopeId::Invocation(id)) => ('i', id),
            Some(StateScopeId::Type(id)) => ('t', u64::from(id)),
        };
        text.strip_prefix(key.0.as_str())
            .and_then(|rest| rest.strip_prefix('#'))
            .and_then(|rest| rest.strip_prefix(marker))
            // `parse` accepts a leading `+`, which `format!` never writes.
            .is_some_and(|digits| {
                !digits.starts_with('+') && digits.parse::<u64>().is_ok_and(|n| n == id)
            })
    }

    /// Reverse of `state_key_display`. Used only by the `__mutsu_state_key::*`
    /// env metadata bridge (a closure's free-var state writeback path, see
    /// `vm_closure_dispatch.rs`), which persists the key as a string `Value`
    /// since `Env` is string-keyed.
    pub(crate) fn state_key_from_display(s: &str) -> crate::state_scope::StateKey {
        use crate::state_scope::StateScopeId;
        for marker in ["#r", "#c", "#i", "#t"] {
            if let Some((base, suffix)) = s.rsplit_once(marker)
                && let Ok(id) = suffix.parse::<u64>()
            {
                let scope = match marker {
                    "#r" => StateScopeId::Routine(id),
                    "#c" => StateScopeId::Block(id),
                    "#i" => StateScopeId::Invocation(id),
                    _ => match u32::try_from(id) {
                        Ok(id) => StateScopeId::Type(id),
                        Err(_) => continue,
                    },
                };
                return (Symbol::intern(base), Some(scope));
            }
        }
        (Symbol::intern(s), None)
    }

    /// The `shared_vars` key under which `key`'s cross-thread `state` cell lives.
    pub(crate) fn shared_state_cell_key(scoped_key: crate::state_scope::StateKey) -> String {
        // `owned_key_from_parts`, not the memoized `owned_key_for_str`: a
        // state key carries the routine's CLONE id (`$n#c17`), so the set of
        // them grows with what the program runs rather than with what it says,
        // and memoizing would be a table that only ever gets bigger.
        MetaNs::SharedState.owned_key_from_parts(&[
            &crate::runtime::runtime_class_query::normalize_state_key(&Self::state_key_display(scoped_key)),
        ])
    }

    pub(crate) fn set_state_var(&mut self, key: crate::state_scope::StateKey, value: Value) {
        // Track C/Track B: once a `state` variable lives in a shared
        // `ContainerRef` cell (StateVarInit under an active thread context),
        // every writeback must go THROUGH the cell, not replace the store
        // entry with a plain snapshot. The block-exit sync
        // (`sync_state_locals`) hands us the mutated plain aggregate; before
        // this write-through, storing it here severed the cell, so the next
        // call's StateVarInit re-read the stale cell content and `state @a` /
        // `state %h` accumulation was lost entirely whenever a thread had
        // ever been spawned (deterministic: `%h<k>++` returned 1,1,1... —
        // t/state-aggregate-shared-cell.t). Writing a cell over a cell (the
        // StateVarInit path itself) keeps the plain insert.
        if let Some(ValueView::ContainerRef(cell)) =
            self.lexicals.state_vars.get(&key).map(Value::view)
            && !value.is_container_ref()
        {
            *cell.lock().unwrap_or_else(|e| e.into_inner()) = value;
            return;
        }
        if self.lexicals.state_vars.insert(key, value).is_none() {
            self.note_unmigrated_state_key(key);
        }
    }

    /// Frame-exit writeback of a `state` local: persist `value` only when the
    /// variable's declaration has run (its `StateVarInit` created the store
    /// entry). A frame that left before reaching the declaration
    /// (`return if $x; state $y = 5;`) must not mark the variable initialized
    /// with the slot's default, or the next call would skip the initializer
    /// (roast S04-declarations/state.t, rakudo#2548).
    // Cost: O(1).
    pub(crate) fn sync_state_var(&mut self, key: crate::state_scope::StateKey, value: Value) {
        match self.lexicals.state_vars.get(&key) {
            None => {}
            // The store already holds this very binding (the cell every
            // `StateVarInit` boxes the variable into): replacing it with
            // itself cost a clone, a release and a re-insert (#7573).
            Some(stored) if stored.same_binding(&value) => {}
            // The variable holds another cell than the store's: a `:=`
            // rebind (`$m := $v`, also from a closure). It rebinds the name
            // for this call only; the next call sees the original state
            // container, as in Rakudo (#22371).
            Some(stored) if stored.is_container_ref() && value.is_container_ref() => {}
            // Every write of the variable goes through its cell, so a bare
            // value is not its own: the variable's block has ended, and its
            // exit took the cell out (`.map({ state $n; my class C { }; ... })`)
            // or put an enclosing variable of the name back (#25706).
            Some(stored) if stored.is_container_ref() => {}
            Some(_) => self.set_state_var(key, value),
        }
    }


    /// Record a key newly inserted into `state_vars` for the next spawn's
    /// migration pass. The list is bounded by the store it indexes: once it
    /// outgrows `state_vars` (a long spawn-free stretch that also removed
    /// entries), it is rebuilt from the store's live keys.
    fn note_unmigrated_state_key(&mut self, key: crate::state_scope::StateKey) {
        self.reap_dead_state_scopes();
        self.lexicals.state_vars_unmigrated.push(key);
        if self.lexicals.state_vars_unmigrated.len() > 2 * self.lexicals.state_vars.len() + 16 {
            self.lexicals.state_vars_unmigrated =
                self.lexicals.state_vars.keys().copied().collect();
        }
    }

    /// Drop the `state` entries of closure clones that no longer exist (see
    /// `state_scope_reaper`). Runs only when the store grows and only once
    /// the dead ids number at least a quarter of the store, so the O(n) sweep
    /// is paid for by the deaths it reclaims: O(1) amortized per dead clone.
    // Cost: O(1) amortized per dead clone; a sweep is O(n), n = state entries.
    fn reap_dead_state_scopes(&mut self) {
        let dead = crate::value::state_scope_reaper::dead_scope_count();
        if dead < 64.max(self.lexicals.state_vars.len() / 4) {
            return;
        }
        let ids: std::collections::HashSet<u64> =
            crate::value::state_scope_reaper::take_dead_scopes()
                .into_iter()
                .collect();
        let is_dead = |key: &crate::state_scope::StateKey| matches!(key.1,
            Some(crate::state_scope::StateScopeId::Routine(id) | crate::state_scope::StateScopeId::Block(id)) if ids.contains(&id));
        let mut removed = Vec::new();
        self.lexicals.state_vars.retain(|key, _| {
            if is_dead(key) {
                removed.push(*key);
                false
            } else {
                true
            }
        });
        if removed.is_empty() {
            return;
        }
        self.lexicals
            .state_vars_unmigrated
            .retain(|key| !is_dead(key));
        if self.threads.shared_vars_active {
            for key in removed {
                self.threads
                    .shared_vars
                    .remove(&Self::shared_state_cell_key(key));
            }
        }
    }

    /// Track C: migrate the `state` variables created since the previous spawn
    /// into shared cells (keyed by their normalized cross-compilation key), so
    /// a routine whose `state` was already mutated before a thread spawned
    /// (`f(); f(); start { f() }`) carries that value into the threads instead
    /// of re-initializing from the declaration. Only seeds cells that don't
    /// exist yet; the value becomes the cell's initial content.
    ///
    /// Only the keys inserted since the last pass need visiting: an older key
    /// was seeded by an earlier pass, and seeding is `seed_if_absent`, so
    /// revisiting it could only ever be a no-op. A key that was removed
    /// (`remove_state_var`, which drops its cell too) and re-created is
    /// re-recorded by `set_state_var`.
    // Cost: O(k), k = state keys inserted since the previous spawn.
    pub(crate) fn seed_unmigrated_state_vars(
        &mut self,
        shared: &crate::runtime::shared_store::SharedStore,
    ) {
        for skey in std::mem::take(&mut self.lexicals.state_vars_unmigrated) {
            let Some(sval) = self.lexicals.state_vars.get(&skey) else {
                continue;
            };
            // A value that is already a cell (every `state` container is
            // celled at `StateVarInit` since Track B slice 3) is published
            // as-is, so the parent and its threads share that one container.
            // Skipping cells here, as this pass once did, made it a no-op for
            // every such variable: `f(); f(); await start { f() }` re-ran the
            // declaration's initializer in the thread.
            let shared_key = Self::shared_state_cell_key(skey);
            shared.seed_if_absent(&shared_key, || {
                if sval.is_container_ref() {
                    sval.clone()
                } else {
                    sval.clone().into_container_ref()
                }
            });
        }
    }


    /// Drop all per-closure-instance captured-variable state for a closure id.
    /// Used by the react drive loop so a `whenever`/`LAST`/`QUIT` callback re-reads
    /// its captured-outer lexicals from the live caller env (which every sibling
    /// callback in the same react block writes back to) instead of restoring a
    /// stale per-instance snapshot that would clobber a sibling's update.
    /// True for the two builtin bases whose subclasses keep their elements in
    /// the instance's `__mutsu_array_storage` and delegate positional methods
    /// to it: `Array` and `List`.
    ///
    /// `class C is List { }` needs the same treatment as `class C is Array { }`
    /// — `List.new` takes its elements positionally and the instance answers
    /// `.elems`/`.join`/`.list`/`AT-POS` from them. Cro's
    /// `Cro::HTTP::MultiValue is List does Stringy` is built exactly that way,
    /// so without this a query string or form body with a repeated key could
    /// not be represented at all.
    pub(crate) fn is_positional_base(name: &str) -> bool {
        name == "Array" || name == "List"
    }



    /// True for the two builtin bases whose subclasses keep their entries in
    /// the instance's `__mutsu_hash_storage` and delegate Associative
    /// methods to it: `Hash` and `Map`. Mirrors [`Self::is_positional_base`].
    ///
    /// `class C is Hash { }` (and, less commonly, `class C is Map { }`) needs
    /// the same treatment `is Array`/`is List` subclasses already get: the
    /// instance's key/value data lives in the backing storage and every
    /// Associative-protocol method (`AT-KEY`, `keys`, `.raku`, ...) answers
    /// from it instead of the generic attribute bag.
    pub(crate) fn is_associative_base(name: &str) -> bool {
        name == "Hash" || name == "Map"
    }

    /// A `role R is Hash` pun instance is a `Mixin` wrapped around the
    /// storage-carrying `Instance` (the pun class itself is withdrawn after
    /// construction). Delegation works on the inner instance; the storage node
    /// is shared, so in-place mutation is seen through the wrapper.
    pub(crate) fn hash_pun_inner(target: &Value) -> Option<Value> {
        let ValueView::Mixin(inner, _) = target.view() else {
            return None;
        };
        match inner.view() {
            ValueView::Instance { attributes, .. }
                if attributes.contains_key(crate::symbol::wk::hash_storage()) =>
            {
                Some((**inner).clone())
            }
            _ => None,
        }
    }

    /// The backing store a fresh `is Hash`/`is Map` subclass instance gets,
    /// seeded from constructor arguments that do not name a declared
    /// attribute. Named `Pair` arguments are already key/value entries; bare
    /// positional arguments are folded in alternating key/value order, just
    /// like `Hash.new`. A `Map` subclass that is not ALSO an `is Hash`
    /// subclass (`Hash` extends `Map`, so its own MRO always contains both)
    /// is backed by an immutable Map — `%m<a> = 1` on it must still raise
    /// like raku's `X::Assignment::RO`, matching how
    /// [`crate::runtime::type_state::TypeState::positional_base_storage`] picks an immutable `List` over a
    /// mutable `Array` for an `is List`-but-not-`is Array` subclass.
    pub(crate) fn associative_base_storage(&mut self, class_key: &str, args: Vec<Value>) -> Value {
        let mut items = Vec::new();
        for arg in args {
            match arg.view() {
                ValueView::Pair(..) | ValueView::ValuePair(..) => items.push(arg),
                _ => items.extend(crate::runtime::utils::value_to_list(&arg)),
            }
        }
        let mut map = ValueMap::default();
        let mut iter = items.into_iter();
        while let Some(item) = iter.next() {
            match item.view() {
                ValueView::Pair(k, v) => {
                    map.insert(k.to_string(), v.clone());
                }
                ValueView::ValuePair(k, v) => {
                    map.insert(k.to_string_value(), v.clone());
                }
                _ => {
                    let value = iter.next().unwrap_or(Value::NIL);
                    map.insert(item.to_string_value(), value);
                }
            }
        }
        let result = Value::hash(map);
        if self.types.class_mro(class_key).iter().any(|n| *n == crate::sym!("Hash")) {
            result
        } else {
            self.tag_container_metadata(
                result,
                super::ContainerTypeInfo {
                    value_type: String::new(),
                    key_type: None,
                    declared_type: Some("Map".to_string()),
                },
            )
        }
    }

    /// Build the shared-store key for a `once` site at bytecode position
    /// `op_ip`. The key combines the enclosing code-object *clone* identity with
    /// the op position, so a `once` fires once per clone (Raku semantics):
    ///
    /// - Inside a **method**, the clone is identified by `(owning class, method)`
    ///   — a stable, per-clone key (unlike the method's per-*call*
    ///   `__mutsu_callable_id`, which is a fresh id every invocation). A method
    ///   fires once per clone: once total for a normal/inherited method (the
    ///   defining class's single clone), and once per composing class for a role
    ///   method (`owner_class` is the composing class there). The innermost
    ///   routine frame is consulted, so a `once` in a closure/sub *nested* in a
    ///   method still keys on that inner clone, not the method's.
    /// - A block (`candidate` 0) keys on the state scope of its clone, the one its
    ///   `state` variables live in.
    /// - Otherwise `__mutsu_callable_id` (set per-clone by the sub/closure call
    ///   dispatch) identifies a specific routine/closure clone — this makes a
    ///   fresh `my sub` clone per loop iteration re-fire, and (being stable across
    ///   a routine's OTF recompiles on worker threads) makes a sub's `once` agree
    ///   across threads.
    /// - Otherwise the innermost block/once scope (top-level / bare-block `once`).
    ///
    /// Neither the method's name nor a sub's clone id tells the candidates of a
    /// multi apart, so `candidate` (`CompiledCode::mark_once_sites`) joins both.
    /// A `multi sub`'s candidate is one clone, which `single_clone`
    /// ([`CompiledCode::single_clone`]) names.
    ///
    /// `op_ip` is unique per `once` site within a single code object. Unlike the old global compile-time counter it is
    /// deterministic across every recompilation of the same source.
    // Cost: O(1).
    pub(crate) fn once_scope_key(
        &self,
        op_ip: usize,
        candidate: u64,
        single_clone: u64,
    ) -> crate::runtime::once_store::OnceKey {
        use crate::runtime::once_store::OnceKey;
        if single_clone != 0 {
            return OnceKey::Candidate {
                declaration: single_clone,
                op: op_ip,
            };
        }
        // A block in a method (`candidate` 0) is a clone of its own.
        if candidate != 0
            && let Some(frame) = self.routine_stack.last()
            && frame.is_method
        {
            return OnceKey::Method {
                package: frame.package,
                name: frame.name,
                op: op_ip,
                candidate,
            };
        }
        // A block runs in the state scope of its clone, whoever calls it: a
        // `.map` or `.sort` does not make a callable frame for its callback.
        if candidate == 0
            && let Some(scope) = self.lexicals.state_scope_id.get()
        {
            return OnceKey::Block { scope, op: op_ip };
        }
        // A named routine called through its code object runs under the id of
        // that object, which each thread and each capture makes anew: its clone
        // is the registration it holds, as for its `state` variables.
        let registration = self
            .routine_stack
            .last()
            .filter(|frame| candidate != 0 && !frame.is_block && frame.name != crate::sym!(""))
            // Each clone of an `our sub` has the id of its code object.
            .filter(|frame| {
                let key = crate::qualified::qualified(frame.package, frame.name);
                self.our_scoped_routine(key).is_none()
            })
            .and_then(|frame| {
                let key = crate::runtime::runtime_var_meta::callable_id_key_for_syms(
                    frame.package,
                    frame.name,
                );
                self.env.get_sym(key).and_then(Value::as_int)
            });
        match registration.or_else(|| self.env.callable_id()) {
            Some(id) if id >= 0 => OnceKey::Callable {
                id,
                op: op_ip,
                candidate,
            },
            _ => OnceKey::Bare {
                scope: self.control.once_scope_stack.last().copied().unwrap_or(0),
                op: op_ip,
            },
        }
    }













    /// The package a closure created right now is lexically inside. A closure
    /// declared in a method of `C` is still lexically inside `C` — `self!priv`
    /// from its body is an in-class call, and it must stay legal when the Sub is
    /// invoked later from a foreign frame. `current_package` is only switched to
    /// the class for some method shapes (class-scoped subs, package lexicals, a
    /// `::`-qualified owner), so fall back to the running method's class.
    ///
    /// Answers with the interned `Symbol` every caller wants: each closure
    /// literal stamps this onto its `SubData`, and building the `String` first
    /// cost a heap allocation plus a re-intern (a thread-local hash of the whole
    /// package name) per creation. The common answer — the current package, with
    /// no method frame in the way — is an atomic load.
    pub(crate) fn lexical_closure_package_sym(&self) -> crate::symbol::Symbol {
        // An attribute default (`has $.x = -> { helper() }`) is lowered at class
        // declaration time but RUN inside the constructing caller's frame, so
        // the routine walk below would see the caller's method and stamp the
        // caller's class onto the closure — the closure then ran under the wrong
        // package and could not see its own class's file-scoped subs (only when
        // `.new` was called from another module, which is what made it look like
        // a scoping mystery). `constructing_class` is set by exactly one place,
        // `eval_attr_default_expr`, and means precisely "we are evaluating an
        // attribute default of this class", so it is the authoritative answer
        // here.
        if let Some(class) = &self.types.constructing_class {
            return crate::symbol::Symbol::intern(class);
        }
        // A closure created inside a METHOD body lexically belongs to that
        // method's class, even when `current_package` still holds the CALLER's
        // package (method dispatch pushes `method_class_stack` but does not
        // re-point `current_package`). Walk past block frames to the innermost
        // routine: if it is a method, its class wins — `start Transform.new`
        // inside TestConnector.connect must capture TestConnector, not the
        // Cro::CompositeConnector frame that invoked it (nested-class short
        // names resolve against the captured package). An innermost SUB frame
        // keeps the package rules (a module sub called from a method must not
        // inherit the method's class).
        for f in self.routine_stack.iter().rev() {
            if f.is_block {
                // A block that was called has its own package, which is not
                // that of a method calling it. The call entered it, and a
                // class body that runs in the block its own.
                if f.callable_id != 0 {
                    return match crate::qualified::is_routine_scoped_package(f.package) {
                        true => f.package,
                        false => self.current_package_sym(),
                    };
                }
                continue;
            }
            // A ROLE method's closure belongs to the role, not to the class the
            // role was composed into: composition rewrites the method's owner
            // to the composer, but its `lexical_package` stays the role. With
            // the composer stamped on, a closure the method hands out (Tinky's
            // Proxy `STORE`) resolved the role's module-internal names against
            // the composer's package chain and got plain strings.
            // A class declared INSIDE the role's body is the exception: its
            // methods' `lexical_package` is the enclosing role too, but their
            // owner is the nested class (`R::Cfg`), whose own file-scoped subs
            // the closure must see (Pakku::Command::Config, mutsu#14870).
            if f.is_method
                && let Some(role) = f.lexical_package
                && self.types.registry().roles.contains_key(role.as_str())
                && !self
                    .types
                    .method_class_stack
                    .last()
                    .is_some_and(|owner| crate::qualified::package_ancestors(owner.name).any(|p| p == role && p != owner.name))
            {
                return role;
            }
            if f.is_method
                && let Some(class) = self.types.method_class_stack.last()
            {
                return class.name;
            }
            // Nor is a sub of the program that a method calls in the class.
            if !f.is_method && f.def_file.is_some() {
                return self.current_package_sym();
            }
            break;
        }
        let pkg = self.current_package_sym();
        if (pkg == crate::symbol::wk::empty_package() || pkg == crate::symbol::wk::global_package())
            && let Some(class) = self.types.method_class_stack.last()
        {
            return class.name;
        }
        pkg
    }






    /// Set up a method dispatch frame for nextsame/callsame support.
    /// Returns true if a frame was pushed (caller must call pop_method_dispatch).
    /// Also pushes a samewith context unconditionally for samewith() support.
    /// True if `(class, method)` has >= 2 *structural* dispatch candidates across
    /// the MRO — i.e. enough overloads that `push_method_dispatch_frame` might build
    /// a deferral (`nextsame`/`callsame`) frame. Counts the same defs
    /// the former per-level MRO walk iterates (non-private; submethods only at
    /// the receiver level) but BEFORE arg-matching and without cloning, so the
    /// result depends only on the registry shape and is memoized in
    /// `dispatch_multi_candidate`. A `false` answer lets the caller skip the full
    /// per-call resolve: arg-matching only reduces the count, so <=1 structural
    /// candidate can never yield >=2 matched candidates (no frame is ever pushed).
    pub(crate) fn has_multiple_dispatch_candidates(
        &mut self,
        class_name: &str,
        method_name: &str,
    ) -> bool {
        // ADR-0019 E3 (design decision 5, adr0019-e2-e4-resolver-core (#7540)):
        // `dispatch_multi_candidate` is generation-blind — it relied entirely
        // on the manual clear blocks, not on `method_generation`.
        self.refresh_method_caches_for_generation();
        let class_sym = crate::symbol::Symbol::intern(class_name);
        let method_sym = crate::symbol::Symbol::intern(method_name);
        if let Some(&c) = self
            .caches
            .dispatch_multi_candidate
            .get(&(class_sym, method_sym))
        {
            return c;
        }
        let mro = self.types.class_mro(class_name);
        let mut count = 0usize;
        'outer: for cn in mro.iter() {
            let is_ancestor = cn.as_str() != class_name;
            let registry = self.types.registry();
            let overloads =
                registry.get_method_overloads_with_role_fallback(cn.as_str(), method_name);
            if let Some(overloads) = overloads {
                for def in &overloads {
                    if def.is_private {
                        continue;
                    }
                    // Submethods are NOT inherited (mirrors the former per-level MRO walk).
                    if def.is_my && is_ancestor {
                        continue;
                    }
                    count += 1;
                    if count >= 2 {
                        break 'outer;
                    }
                }
            }
        }
        let multi = count >= 2;
        self.caches
            .dispatch_multi_candidate
            .insert((class_sym, method_sym), multi);
        multi
    }


    /// Whether a multi *sub* `name` (in `pkg`) has a dispatch that is purely
    /// type+arity based — the function analogue of `multi_dispatch_type_cacheable`.
    /// False when any candidate is value-/identity-dependent (`where` / literal /
    /// subset / `:D`/`:U` smiley / coercion), so its winner can't be keyed on the
    /// positional arg types alone. Memoized per `(package, name)`.
    pub(crate) fn func_multi_dispatch_type_cacheable(
        &mut self,
        pkg_sym: Symbol,
        name_sym: Symbol,
        name: &str,
    ) -> bool {
        // A name some loaded compunit kept private resolves differently
        // depending on which unit is asking, and this cache is keyed by
        // (package, name) only — never cache such a name's winner.
        if self.module.is_unit_scoped_routine_name(name) {
            return false;
        }
        let generation = self.caches.fn_resolve_gen;
        if let Some(c) = self
            .caches
            .func_multi_type_cacheable
            .get(generation, &(pkg_sym, name_sym), || self.dispatch.fn_family_gens.of_name(name_sym))
        {
            return c;
        }
        let candidates = self.resolve_all_multi_candidates_indexed(name);
        // The per-candidate rule lives in `dispatch_narrow.rs` because the
        // per-argument-type refinement there must narrow away exactly the
        // candidates that make this gate say `false`; two copies of the rule
        // could drift apart and make that refinement unsound.
        let value_dependent = candidates
            .iter()
            .any(|def| self.def_has_value_dependent_param(def));
        // A SINGLE candidate counts. The gate used to require two, on the
        // reasoning that one candidate is what the name-keyed light-call caches
        // already handle — but a lone `multi sub` is registered only under its
        // arity key (`GLOBAL::ok/2`), so the resolver's exact-name lookup misses
        // and every call pays the full candidate walk. That is the shape of
        // rakudo's own `Test.rakumod` (`multi sub ok(Mu $cond, $desc = '')`),
        // where it was the single largest per-assertion cost
        // (vendor-real-test-module-flip, #7554). The value-dependency analysis
        // above is what makes a cached winner sound, and it does not care how
        // many candidates there are.
        let cacheable = !candidates.is_empty() && !value_dependent;
        self.caches
            .func_multi_type_cacheable
            .insert(
                generation,
                self.caches.fn_resolve_gen,
                || self.dispatch.fn_family_gens.of_name(name_sym),
                (pkg_sym, name_sym),
                cacheable,
            );
        cacheable
    }

    /// Resolve a multi *sub* winner, consulting the sound multi-function
    /// resolution cache (`func_multi_resolve_cache`) for a type+arity-deterministic
    /// multi — avoiding the per-call registry walk + candidate match/rank/dedup in
    /// `resolve_function_with_types`. Falls back to a fresh resolve for un-keyable
    /// args (named/Junction/container), value-dependent multis, and AMBIGUOUS
    /// results (which must re-raise their pending dispatch error every call).
    /// Behaviorally identical to `resolve_function_with_types` for the caller.
    ///
    /// This used to have a `_keyed` twin reporting whether the answer came from
    /// the sound *type-keyed* path — i.e. was a pure function of
    /// `(package, name, argument type keys)` and so depended on nothing else
    /// about the call, `pending_call_arg_sources` included. That flag existed to
    /// license `find_compiled_function_memo` handing one resolution forward to a
    /// second consumer, on the reasoning that the un-keyed fallback runs the
    /// full `resolve_function_with_types` candidate walk, which *does* read
    /// `pending_call_arg_sources` (an `is rw` parameter accepts only a writable
    /// lvalue), so two resolutions of the same call under different pending
    /// sources may legitimately differ (#7573). Both consumers of that memo turn
    /// out to resolve and consume inside a single dispatch of a single call,
    /// where the pending sources are fixed, so the memo is handed over
    /// unconditionally and the flag has no reader left (#7886).
    pub(crate) fn resolve_function_multi_cached(&mut self, name: &str, args: &[Value]) -> Resolved {
        self.resolve_function_multi_cached_sym(name, Symbol::intern(name), args, &CallSite::none())
    }

    /// [`Self::resolve_function_multi_cached`] for a caller that already holds
    /// the callsite name's `Symbol`. `find_compiled_function_inner` is handed
    /// one by #8346 and then re-interned the same name here for this cache's
    /// key, once per dispatch (#7766 unit 2 item 4).
    pub(crate) fn resolve_function_multi_cached_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
        args: &[Value],
        site: &CallSite,
    ) -> Resolved {
        debug_assert_eq!(Symbol::lookup(name), Some(name_sym));
        let Some(arg_keys) = self.multi_arg_type_keys_with_named_at(args, site) else {
            return self.resolve_function_with_types_at(name, args, site);
        };
        // A compunit-scoped family's winner depends on the executing unit,
        // which the key does not carry (#11081, `runtime/unit_multi_scope.rs`).
        if self.module.operator_has_import_scope_sym(name_sym) {
            return self.resolve_function_with_types_at(name, args, site);
        }
        // The atomic mirror, not `current_package()`: the owned form is a
        // `RwLock` read plus a `String` heap allocation on a path that runs on
        // every multi call, and both spellings intern to the same symbol.
        let pkg_sym = self.current_package_sym();
        if !self.func_multi_dispatch_type_cacheable(pkg_sym, name_sym, name)
            // The family carries a value-dependent candidate, but the winner is
            // still a pure function of the argument types whenever every such
            // candidate is ruled out by its DECLARED base types for these
            // argument types — which is the whole of the subset-typed case
            // ([#8696](https://github.com/tokuhirom/mutsu/issues/8696) step 2).
            && !self.func_multi_argkeys_cacheable(pkg_sym, name_sym, name, args, &arg_keys)
        {
            return self.resolve_function_with_types_keyed(name, args, Some(&arg_keys), site);
        }
        let key = (pkg_sym, name_sym, arg_keys);
        let generation = self.caches.fn_resolve_gen;
        if let Some(hit) = self
            .caches
            .func_multi_resolve_cache
            .get(generation, &key, || self.dispatch.fn_family_gens.of_name(name_sym))
        {
            return Ok(hit.clone());
        }
        // A dispatch error (ambiguity, a `where` that died) must be raised on
        // every call, so only an answer is cached.
        let resolved = self.resolve_function_with_types_keyed(name, args, Some(&key.2), site)?;
        // Tagged with the generation the resolution ran under: the resolve
        // itself cannot write the functions map, but assert that rather than
        // assume it, since a stale tag would be served as fresh.
        debug_assert_eq!(generation, self.caches.fn_resolve_gen);
        self.caches
            .func_multi_resolve_cache
            .insert(
                generation,
                self.caches.fn_resolve_gen,
                || self.dispatch.fn_family_gens.of_name(name_sym),
                key,
                resolved.clone(),
            );
        Ok(resolved)
    }

    /// True when `class_name`'s MRO (or direct parents) includes a builtin
    /// metamodel class, i.e. the class is a user-defined HOW. Gated by the
    /// registry-level `has_metamodel_how_classes` flag so programs that never
    /// declare a HOW subclass pay a single bool read per method dispatch.
    pub(crate) fn is_metamodel_how_class(&self, class_name: &str) -> bool {
        let reg = self.types.registry();
        if !reg.has_metamodel_how_classes {
            return false;
        }
        reg.classes.get(class_name).is_some_and(|cd| {
            cd.mro
                .iter()
                .any(|c| is_metamodel_class_name(c.as_str()))
                || cd.parents.iter().any(|c| is_metamodel_class_name(c))
        })
    }


    /// Push the samewith context for a method dispatch, plus a metamodel
    /// dispatch context when the receiver is a user-defined HOW class (so
    /// `callsame` can reach the native metamodel method as the last
    /// candidate). Always pair with `pop_method_samewith_context`.
    // Cost: O(1) when no unit mentions `samewith` or a deferral builtin;
    // otherwise O(a), a = the call's argument count (copied into the context).
    pub(crate) fn push_method_samewith_context(
        &mut self,
        receiver_class: &str,
        method_name: &str,
        args: &[Value],
        invocant: Option<Value>,
    ) {
        self.push_method_samewith_context_named(
            Symbol::intern(receiver_class),
            std::borrow::Cow::Owned(method_name.to_string()),
            args,
            invocant,
        );
    }

    /// [`Self::push_method_samewith_context`] for a caller that holds the
    /// method name as an interned `&'static str`: the context borrows it, so
    /// the common call (no deferral builtin anywhere in the program) allocates
    /// nothing for the name.
    /// Returns the context's copy of the arguments, when it made one, so a
    /// deferral entry pushed for the same call can share it instead of
    /// copying them again.
    // Cost: O(1) when no unit mentions `samewith` or a deferral builtin;
    // otherwise O(a), a = the call's argument count (copied into the context).
    pub(crate) fn push_method_samewith_context_named(
        &mut self,
        receiver_sym: Symbol,
        name: std::borrow::Cow<'static, str>,
        args: &[Value],
        invocant: Option<Value>,
    ) -> Option<std::sync::Arc<[Value]>> {
        // Nothing in the program can read the invocant, the arguments or the
        // metamodel entry below (see `opcode::samewith_context_possible`): the
        // only reader left wants the routine name for an error message.
        if !crate::opcode::samewith_context_possible() {
            self.dispatch.push_samewith_context_named(name, None, None);
            return None;
        }
        // A role mixed into a class's native HOW (`$class.HOW does
        // SomeHOWRole`, Staticish) dispatches with the role as
        // `receiver_class`; its `callsame` must still reach the native
        // metamethod, exactly like a user HOW subclass's.
        let native_how_mixin = invocant.as_ref().is_some_and(|inv| {
            matches!(inv.view(), crate::value::ValueView::Mixin(..))
                && Self::how_target_from_value(inv).is_some()
        });
        let shared: std::sync::Arc<[Value]> = std::sync::Arc::from(args);
        self.dispatch.push_samewith_context_named(name.clone(), invocant, Some(shared.clone()));
        if native_how_mixin || self.is_metamodel_how_class_sym(receiver_sym) {
            self.dispatch.metamodel_dispatch_stack.push((
                self.dispatch.samewith_context_stack.len(),
                receiver_sym.as_str().to_string(),
                name.to_string(),
                args.to_vec(),
            ));
        }
        Some(shared)
    }


    /// ADR-0019 E9a/E9b-2: candidates from the deferral expansion whose
    /// signature matches this call's args. The actual invocant is supplied so
    /// a candidate's `where` clause can use `self` while the dispatch frame is
    /// being built. First half of [`Self::push_method_dispatch_frame`]'s
    /// computation, before its "skip the chosen winner" step.
    ///
    /// A non-`multi` candidate is always included regardless of whether its
    /// signature matches `args`: only a `multi` participates in Raku's
    /// signature-based overload resolution, so a plain method override is a
    /// valid `nextwith`/`callwith` deferral target no matter what arity it
    /// was declared with. `args` here is the shape of the ORIGINAL call, but
    /// `nextwith`/`callwith` can (and routinely do) hand the deferred call a
    /// DIFFERENT argument list — filtering a plain override out here because
    /// its arity doesn't match the original call wrongly hides it even when
    /// it would perfectly match the args `nextwith` is about to use (#8654).
    ///
    /// The second list names the classes whose `multi`s joined without a match:
    /// the dispatch of a class above the winner's is made with the arguments
    /// the chain hands on when none of its candidates takes the call's own, or
    /// when the winner is no `multi` (`method_defer_parent_multis.rs`).
    // Cost: O(c), c = candidates in the expansion, one signature match each;
    // times the `is default` ones among them.
    pub(super) fn matched_deferral_candidates(
        &mut self,
        receiver_class: &str,
        method_name: &str,
        args: &[Value],
        invocant: &Value,
        matched_winner: Option<(Symbol, u64)>,
    ) -> Result<(super::method_defer_parent_multis::RankedCandidates, Vec<Symbol>), RuntimeError> {
        let role_bindings = self.types.registry().get_role_param_bindings(receiver_class);
        let expansion = self.deferral_expansion_shared(receiver_class, method_name);
        // The class whose dispatch `args` are for, and whether it was a multi's.
        let mut called: Option<(Symbol, bool)> = None;
        let mut matched: Vec<bool> = Vec::with_capacity(expansion.len());
        for (owner, def) in expansion.iter() {
            let owner = *owner;
            // The parent's dispatch is a new one: nothing to match yet.
            if def.is_multi && called.is_some_and(|(called, multi)| called != owner && !multi) {
                matched.push(false);
                continue;
            }
            // An only method between ends the dispatch the call made.
            if !def.is_multi && let Some((_, multi)) = &mut called {
                *multi = false;
            }
            // Reuse only the resolved winner's successful applicability test;
            // every other multi candidate still needs its own signature match.
            // A candidate whose match runs a `where`/subset predicate is
            // matched only when the chain reaches it (#20076).
            let is_winner = matched_winner.is_some_and(|(matched_owner, fp)| {
                owner == matched_owner && self.caches.method_def_fingerprint(def) == fp
            });
            let takes = !def.is_multi
                || is_winner
                || self.method_joins_chain(receiver_class, def, args, role_bindings.as_ref(), invocant)?;
            if takes {
                called.get_or_insert((owner, def.is_multi));
            }
            matched.push(takes);
        }
        let yielding = self.yielding_methods(Symbol::intern(method_name), &expansion, &matched)?;
        let mut unmatched: Vec<Symbol> = Vec::new();
        let mut all_candidates = Vec::with_capacity(expansion.len());
        // A class below the one that answered had its turn before the call.
        let mut below = true;
        for (((owner, def), takes), yields) in expansion.iter().zip(&matched).zip(yielding) {
            // Another candidate of its dispatcher stands before it.
            use super::resolution_method_rank::method_rank_params;
            if yields {
                continue;
            }
            // So is one that ties with the candidate its `is item` picks.
            let outpicked = expansion.iter().zip(&matched).any(|((at, other), takes)| {
                let (one, two) = (method_rank_params(other), method_rank_params(def));
                *takes
                    && at == owner
                    && !def.is_default
                    && !other.is_default
                    && self.item_traits_pick(&one, &two, args)
                    && self.tie_without_conditions(&one, &two)
            });
            if outpicked {
                continue;
            }
            below &= called.is_some_and(|(called, _)| called != *owner);
            if !takes {
                let own_class = called.is_none_or(|(called, _)| called == *owner) || below;
                let class_answers = expansion
                    .iter()
                    .zip(&matched)
                    .any(|((other, def), takes)| other == owner && *takes && def.is_multi);
                if own_class || class_answers {
                    continue;
                }
                if !unmatched.contains(owner) {
                    unmatched.push(*owner);
                }
            }
            all_candidates.push((*owner, std::sync::Arc::clone(def)));
        }
        Ok((all_candidates, unmatched))
    }

    /// ADR-0019 E9b-2: build and push the SINGLE wrap-prefixed
    /// `MethodDispatchFrame` for a method-wrap entry site — the below-
    /// outermost wrappers (in call order), the winner as a `wraps_spliced:
    /// true` `Candidate`, then the MRO tail. Shared by the two method-wrap
    /// entry sites (`class_dispatch.rs`'s `run_instance_method_celled`,
    /// `vm_call_method_compiled.rs`'s `check_method_wrap_chain`), which then
    /// invoke `chain`'s outermost wrapper (`chain.last()`) directly with
    /// `[invocant, ...args]` — mirrors the pattern every other VM call site
    /// uses `push_method_dispatch_frame` for, kept as a `pub(crate)`
    /// Interpreter method (rather than the caller touching
    /// `method_dispatch_stack` directly) so `vm/` call sites do not need
    /// visibility into private `runtime` fields/modules.
    #[allow(clippy::too_many_arguments)]
    pub(crate) fn push_wrapped_method_dispatch_frame(
        &mut self,
        receiver_class: &str,
        method_name: &str,
        args: &[Value],
        invocant: Value,
        owner_class: Symbol,
        method_def: &std::sync::Arc<super::MethodDef>,
        chain: &[(u64, Value)],
    ) -> Result<(), RuntimeError> {
        // The candidates after the wrapped one are the frame an unwrapped call
        // of it would build: its user MRO tail and, past that, the native
        // base candidate (`DeferralEntry::Native`) -- `Mu.new` for a user
        // `method new`, the default rendering for a `gist`, ... A wrapped
        // `method new { callsame }` reached nothing without it (OO::Monitors
        // wraps every method of a `monitor`: Curlie's `new`).
        let winner = super::method_dispatch_lazy::MethodDispatchWinner {
            owner: owner_class,
            fingerprint: self.caches.method_def_fingerprint(method_def),
            rw_params: method_def.rw_scalar_positionals(),
        };
        let unwrapped = self.build_method_dispatch_frame(
            receiver_class,
            method_name,
            args.to_vec(),
            invocant.clone(),
            0,
            Some(winner),
        )?;
        let mro_tail = unwrapped.remaining;
        let rw_params =
            super::builtins_dispatch_next::rw_scalar_positional_params(&method_def.param_defs);
        let dispatch_token = self.dispatch.next_dispatch_token();
        // Save the pending call-site arg sources BEFORE the outermost
        // wrapper's own binding consumes them: the `Wrapper`/wraps_spliced
        // `Candidate` advance legs in `dispatch_next_candidate` restore this
        // so an `is rw`/sigilless param anywhere in the chain still binds to
        // the true call-site variable (`t/wrap-invocant-arg-source.t`).
        let arg_sources = self.dispatch.pending_call_arg_sources().cloned();
        // Below-outermost wrappers, in call order (second-outermost first,
        // innermost/oldest last) — the outermost is invoked directly by the
        // caller, mirroring today's "outermost runs, the rest are remaining"
        // shape.
        let mut remaining: Vec<super::DeferralEntry> =
            Vec::with_capacity(chain.len() + mro_tail.len());
        for i in (0..chain.len() - 1).rev() {
            remaining.push(super::DeferralEntry::Wrapper(chain[i].1.clone()));
        }
        remaining.push(super::DeferralEntry::Candidate {
            owner: owner_class,
            def: std::sync::Arc::clone(method_def),
            wraps_spliced: true,
            unmatched: false,
        });
        remaining.extend(mro_tail);
        self.dispatch
            .method_dispatch_stack
            .push(super::MethodDispatchFrame {
                receiver_class: receiver_class.to_string(),
                invocant,
                args: args.to_vec(),
                remaining,
                rw_params,
                dispatch_token,
                arg_sources,
                // The caller invokes chain's outermost wrapper directly right
                // after this push, so this frame always STARTS inside wrapper
                // code (even when `chain.len() == 1` and `remaining` holds no
                // `Wrapper` entry at all).
                in_wrapper: true,
                exhausted_falls_through: false,
            });
        self.dispatch.capture_handoff = Some(dispatch_token);
        Ok(())
    }








    /// Push a multi dispatch frame for callsame/nextsame/callwith/nextwith support.
    /// Returns true if a frame was pushed (i.e. there are remaining candidates).
    ///
    /// Takes the callsite name in both forms: every caller is a `CallFunc`-
    /// shaped site holding the name's `Symbol` already, via
    /// [`crate::opcode::CompiledCode::const_sym`] (#7766 unit 2 item 4).
    pub(crate) fn push_multi_dispatch_frame_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
        args: &[Value],
        site: &CallSite,
    ) -> bool {
        self.push_multi_dispatch_frame_with_winner_sym(name, name_sym, args, None, site)
    }

    /// [`Self::push_multi_dispatch_frame_sym`], told which candidate is being
    /// called instead of resolving the name a second time.
    ///
    /// The frame only needs the winner to (a) exclude it from `remaining` and
    /// (b) read its scalar `is rw` params, so a caller that already holds the
    /// resolved `FunctionDef` — `compile_and_call_function_def` is handed one —
    /// can hand it over. That matters beyond the saved registry walk: for a
    /// `multi` whose candidates carry `where` constraints the resolution is not
    /// cacheable (`func_multi_dispatch_type_cacheable` refuses a value-dependent
    /// multi), so a second resolution *re-runs user code*. Rakudo resolves a
    /// call once; so should we (#7886).
    ///
    /// The callsite name arrives already interned (#7766 unit 2 item 4).
    pub(crate) fn push_multi_dispatch_frame_with_winner_sym(
        &mut self,
        name: &str,
        name_sym: Symbol,
        args: &[Value],
        winner: Option<&FunctionDef>,
        site: &CallSite,
    ) -> bool {
        debug_assert_eq!(Symbol::lookup(name), Some(name_sym));
        // Collect ALL multi candidates regardless of arg matching. This is
        // needed because callwith() can re-dispatch with different args, so
        // candidates that don't match the original args may match the new ones.
        // Memoized per (name, package context, registry generation): the list
        // is identical from one call of the same multi to the next.
        let all_candidates = self.resolve_all_multi_candidates_cached_sym(name, name_sym);
        // A name with no multi candidates at all is a plain sub: it establishes
        // no dispatcher, so `nextsame` from its body correctly dies with
        // X::NoDispatcher (`roast/S06-multi/redispatch.t` test 10).
        if all_candidates.is_empty() {
            return false;
        }
        // A `multi` with a SINGLE candidate is still a dispatcher — it merely
        // has no NEXT candidate. Rakudo makes `nextsame`/`callsame`/`nextwith`/
        // `callwith` in the last (or only) candidate legal and Nil-valued, so
        // the frame must exist with an empty `remaining`; without it
        // `dispatch_next_candidate` fell all the way through to "nextsame is
        // not in the dynamic scope of a dispatcher" (roast test 9, "It's ok to
        // call nextsame in the last/only candidate"). Skip the winner
        // resolution below: with one candidate there is nothing to filter out
        // and no rw value to chain forward.
        if all_candidates.len() == 1 {
            let dispatch_token = self.dispatch.next_dispatch_token();
            self.dispatch.multi_dispatch_stack.push((
                name.to_string(),
                super::MultiRemaining::empty(),
                args.to_vec(),
                Vec::new(),
                dispatch_token,
            ));
            return true;
        }
        // Identify the candidate currently being called by the DETERMINISTIC
        // dispatch winner (the same resolver the interpreter's inline frame uses),
        // NOT a HashMap-ordered first match. `resolve_all_matching_candidates` is
        // HashMap-ordered, so its `.first()` is not reliably the winner: when the
        // narrowest candidate is declared after a broader one, callsame/nextsame
        // would redispatch to the wrong (or the same) candidate, flaking ~50% of
        // the time with the process hash seed. The winner is excluded from
        // `remaining` so redispatch targets the OTHER candidates.
        // Resolve the deterministic winner ONCE (the sound multi-resolution cache
        // skips the registry walk + match/rank for a type+arity-deterministic
        // multi) and reuse it for both the fingerprint identity and the rw-param
        // capture below — the previous code resolved it twice per call.
        let resolved_def;
        let current_def: Option<&FunctionDef> = match winner {
            Some(def) => Some(def),
            None => {
                // A dispatch error here is the call's own, already raised
                // (or not) by whoever resolved it; only the winner matters.
                resolved_def = self
                    .resolve_function_multi_cached_sym(name, name_sym, args, site)
                    .ok()
                    .flatten();
                resolved_def.as_deref()
            }
        };
        let current_fp = current_def.map(|def| def.body_fingerprint());
        // Share the memoized candidate list instead of copying every candidate
        // but the winner into a fresh Vec: that copy ran on every call of every
        // multi with two or more candidates, and almost no call ever redispatches
        // (#8727). `MultiRemaining` skips the winner lazily, so the push is O(1).
        let remaining = super::MultiRemaining::new(all_candidates, current_fp);
        // Capture the FIRST (winning) candidate's scalar rw params so a
        // nextsame+rw redispatch can chain the rw value through it (§D).
        let rw_params = current_def
            .map(|def| super::builtins_dispatch_next::rw_scalar_positional_params(&def.param_defs))
            .unwrap_or_default();
        let dispatch_token = self.dispatch.next_dispatch_token();
        // Push unconditionally, even when the winner filter left `remaining`
        // empty (every candidate shares the winner's body fingerprint): being a
        // multi is what makes this a dispatcher, not having somewhere to defer
        // to. An empty frame is exactly the "no next candidate -> Nil" case.
        self.dispatch.multi_dispatch_stack.push((
            name.to_string(),
            remaining,
            args.to_vec(),
            rw_params,
            dispatch_token,
        ));
        true
    }








}

/// The wrap dispatch frame key of `value`, a wrapped routine (0 for
/// anything else): [`wrap_frame_id`].
// Cost: O(1).
pub(crate) fn wrapped_sub_value_id(value: &Value) -> u64 {
    match crate::runtime::Interpreter::unwrap_callable_mixin(value.clone()).view() {
        ValueView::Sub(data) => wrap_frame_id(&data),
        _ => 0,
    }
}

/// What the wrap dispatch frame of routine `data` is keyed by: its `Sub`
/// id, or, for a multi family's dispatcher (a fresh `Sub` for each
/// `&name` mention), its family cell, tagged in the top bit so it cannot
/// meet a `Sub` id.
// Cost: O(1).
pub(crate) fn wrap_frame_id(data: &crate::value::SubData) -> u64 {
    if data.env.contains_key("__mutsu_multi_dispatch_name")
        && crate::runtime::dispatch_state::handle_routine_name(data).is_none()
    {
        return (data.routine_cell.key() as u64) | (1 << 63);
    }
    data.id
}

/// Name of a builtin metamodel class a user HOW can inherit from.
pub(crate) fn is_metamodel_class_name(name: &str) -> bool {
    matches!(
        name,
        "Metamodel::ClassHOW"
            | "Metamodel::GrammarHOW"
            // A role metaclass is subclassed by exactly the same protocol
            // (`class BundleHOW is Metamodel::ParametricRoleHOW { method
            // new_type(|) { ... callsame ... } }` — Test::Async), so its
            // subclasses need the metamodel dispatch frame too or
            // `callsame` cannot reach the native metamethod.
            | "Metamodel::ParametricRoleHOW"
            // A subset metaclass too: `callwith`/`nextwith` from a
            // `new_type` override reaches the native subset-minting
            // `new_type` (#16347).
            | "Metamodel::SubsetHOW"
    )
}

impl crate::runtime::control_state::ControlState {
    /// The shared cross-thread `once` result store (see [`Interpreter::once_scope_key`]).
    pub(crate) fn once_store(&self) -> &std::sync::Arc<crate::runtime::once_store::OnceStore> {
        &self.once_values
    }

    pub(crate) fn push_once_scope(&mut self, scope: u64) {
        self.once_scope_stack.push(scope);
    }

    pub(crate) fn pop_once_scope(&mut self) {
        self.once_scope_stack.pop();
    }

    pub(crate) fn next_once_scope_id(&mut self) -> u64 {
        let scope = self.next_once_scope_id;
        self.next_once_scope_id += 1;
        scope
    }
}

impl crate::runtime::thread_sharing::ThreadSharing {
    /// Track C: get-or-create a shared `ContainerRef` cell for a `state` variable
    /// in `shared_vars` (the cross-thread store), keyed by `key`. Used while a
    /// thread is running so that concurrent calls to the same routine — e.g.
    /// `await (^3).map: { start f() }` where `f` has `state $n` — share one live
    /// cell instead of each thread initializing its own snapshot. The get-or-init
    /// is atomic under the `shared_vars` write lock, so the first caller seeds the
    /// cell (from `initial`) and the rest observe it. Returns the cell value.
    pub(crate) fn get_or_init_shared_state_cell(&self, key: &str, initial: Value) -> Value {
        self.shared_vars.get_or_init_cell(key, || {
            // Track B slice 3: aggregates are celled at StateVarInit in every mode,
            // so the pre-thread seed may already BE a cell — adopt it rather than
            // double-wrapping (a cell inside a cell would break every deref path).
            if initial.is_container_ref() {
                initial
            } else {
                initial.into_container_ref()
            }
        })
    }
}

impl crate::runtime::topic_state::TopicState {
    pub(crate) fn when_matched(&self) -> bool {
        self.when_matched.get()
    }

    pub(crate) fn set_when_matched(&self, v: bool) {
        self.when_matched.set(v);
    }
}

impl crate::runtime::resolution_caches::ResolutionCaches {
    /// Structural fingerprint of a method body, memoized by its body-`Arc`
    /// pointer (see `method_body_fp_cache`). Use this instead of calling
    /// `function_body_fingerprint` directly on the method-redispatch hot path
    /// (`nextsame`/`samewith`/multi-method deferral): the raw call
    /// Debug-traverses the entire body AST every time, which a perf profile of a
    /// samewith-tight loop showed dominating the redispatch cost.
    pub(crate) fn method_def_fingerprint(&mut self, def: &MethodDef) -> u64 {
        let key = Arc::as_ptr(&def.body) as usize;
        if let Some((_, fp)) = self.method_body_fp_cache.get(&key) {
            return *fp;
        }
        let fp = crate::ast::function_body_fingerprint(&def.params, &def.param_defs, &def.body);
        self.method_body_fp_cache
            .insert(key, (def.body.clone(), fp));
        fp
    }
}

impl crate::runtime::type_state::TypeState {
    /// [`crate::runtime::type_state::TypeState::push_method_class`] for a call a reflection handle authorizes:
    /// the private-method trust check sees `class_name` as the caller.
    pub(crate) fn push_method_class_authorizing_private(&mut self, class_name: &str) {
        self.method_class_stack
            .push(super::MethodClassFrame::new_authorizing_private(
                crate::symbol::Symbol::intern(class_name),
            ));
    }

    /// Current `method_class_stack` depth (ADR-0072: recorded when a `CATCH`
    /// region is entered).
    pub(crate) fn method_class_depth(&self) -> usize {
        self.method_class_stack.len()
    }

    pub(crate) fn method_class_stack_top(&self) -> Option<String> {
        self.method_class_stack
            .last()
            .map(|f| f.name.resolve())
    }

    /// The owners on the method-class stack, innermost first.
    pub(crate) fn method_class_stack_syms_rev(
        &self,
    ) -> impl Iterator<Item = crate::symbol::Symbol> + '_ {
        self.method_class_stack.iter().rev().map(|f| f.name)
    }
}

impl crate::runtime::lexical_state::LexicalState {
    /// Remove the escaping-our names (and env-param names) that are in the current sets but
    /// not in `before_names` / `before_params`: the ones an `EVAL` unit's code added.
    // Cost: O(n), n = names in the current sets.
    pub(crate) fn drop_escaping_names_added_since(
        &mut self,
        before_names: &std::collections::HashSet<String>,
        before_params: &std::collections::HashSet<String>,
    ) {
        let added: Vec<String> = self.escaping_our_lexical_names
            .iter()
            .filter(|n| !before_names.contains(*n))
            .cloned()
            .collect();
        if !added.is_empty() {
            let table = crate::runtime::cow_table_mut(&mut self.escaping_our_lexical_names);
            for name in &added {
                table.remove(name);
            }
        }
        let added: Vec<String> = self.escaping_our_env_param_names
            .iter()
            .filter(|n| !before_params.contains(*n))
            .cloned()
            .collect();
        if !added.is_empty() {
            let table = crate::runtime::cow_table_mut(&mut self.escaping_our_env_param_names);
            for name in &added {
                table.remove(name);
            }
        }
    }

    /// A runtime-written process-level dynamic, keyed by its env spelling
    /// (`*name`/`@*name`/`%*name`). See [`LexicalState::process_dynamics`](crate::runtime::lexical_state::LexicalState::process_dynamics).
    pub(crate) fn get_process_dynamic(&self, key: &str) -> Option<Value> {
        self.process_dynamics.get(key)
    }

    /// Whether any process-level dynamic was ever written at run time.
    // Cost: O(1), one relaxed load.
    #[inline]
    pub(crate) fn process_dynamics_published(&self) -> bool {
        self.process_dynamics.is_populated()
    }

    pub(crate) fn process_dynamics_contains(&self, key: &str) -> bool {
        self.process_dynamics.contains(key)
    }

    /// `nqp::gethllsym($hll, $name)` — see [`LexicalState::hll_syms`](crate::runtime::lexical_state::LexicalState::hll_syms). Absent
    /// on real MoarVM means the native-null sentinel; mutsu has no separate
    /// representation from `Nil`, matching `nqp::ifnull`'s own simplification.
    pub(crate) fn get_hll_sym(&self, hll: &str, name: &str) -> Value {
        self.hll_syms
            .get(&(hll.to_string(), name.to_string()))
            .cloned()
            .unwrap_or(Value::NIL)
    }

    /// `nqp::bindhllsym($hll, $name, $value)`.
    pub(crate) fn set_hll_sym(&mut self, hll: String, name: String, value: Value) {
        self.hll_syms.insert((hll, name), value);
    }

    pub(crate) fn get_state_var(&self, key: crate::state_scope::StateKey) -> Option<&Value> {
        self.state_vars.get(&key)
    }

    /// Whether the state store holds exactly `value`'s binding under `key`
    /// (the steady state of a loop body's `state` cell), so a writeback has
    /// nothing to do. Lets a caller skip cloning the value it would hand to
    /// [`Interpreter::sync_state_var`].
    // Cost: O(1).
    pub(crate) fn state_var_holds(&self, key: crate::state_scope::StateKey, value: &Value) -> bool {
        self.state_vars
            .get(&key)
            .is_some_and(|stored| stored.same_binding(value))
    }
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Check whether we're already inside a wrap dispatch for a given sub.
    pub(crate) fn is_wrap_dispatching(&self, sub_id: u64) -> bool {
        self.wrap_dispatch_stack
            .iter()
            .any(|f| f.sub_id == sub_id)
    }

    /// Whether a parse-time `BEGIN` left a wrap on some scope routine's
    /// static prototype (ADR-20879 R1).
    ///
    /// The routine-entry TRIR doors ask this instead of
    /// [`crate::runtime::dispatch_state::DispatchState::any_routine_wrapped`]: the routine they enter was resolved by
    /// a path that already sent a wrapped callee to its chain (the name-keyed
    /// caches never hold one, and a wrap retires them), and each call the
    /// chunk makes checks its own callee by name. What that cannot see is a
    /// scope routine the chunk registers without going through the
    /// registration that adopts its prototype, so a pending prototype still
    /// keeps every chunk out. A wrap anywhere else in the program (NativeCall's
    /// `$!do` rebind is one) no longer does (#21074's Geographic-names).
    // Cost: O(1) (a read lock and an emptiness test).
    #[inline]
    pub(crate) fn any_scope_routine_prototype(&self) -> bool {
        !self.wraps.read().site_prototypes.is_empty()
    }

    /// ADR-0019 E9b-0: mint the next push-order token for a wrap/method/multi
    /// dispatch frame. `dispatch_next_candidate`/`builtin_lastcall`/
    /// `builtin_nextcallee` compare tokens across all three deferral stacks and
    /// select the highest (innermost) live frame instead of a fixed
    /// wrap-then-method-then-multi search order.
    pub(crate) fn next_dispatch_token(&mut self) -> u64 {
        self.dispatch_token_counter += 1;
        self.dispatch_token_counter
    }

    pub(crate) fn pop_wrap_dispatch_frame(&mut self) {
        self.wrap_dispatch_stack.pop();
    }

    /// Pop a multi dispatch frame (must only be called if push returned true).
    pub(crate) fn pop_multi_dispatch(&mut self) {
        self.multi_dispatch_stack.pop();
    }

    /// [`crate::runtime::dispatch_state::DispatchState::push_samewith_context`] with the name already owned or
    /// borrowed from an interned symbol, so a caller holding a `Symbol` pays
    /// no allocation for it.
    // Cost: O(1).
    pub(crate) fn push_samewith_context_named(
        &mut self,
        name: std::borrow::Cow<'static, str>,
        invocant: Option<Value>,
        args: Option<std::sync::Arc<[Value]>>,
    ) {
        self.samewith_context_stack
            .push(super::SamewithContext {
                name,
                invocant,
                proto_method_owner: None,
                callable: None,
                args,
            });
    }

    /// Push a samewith context for an anonymous routine invoked through its
    /// callable value. Such a routine has no name in the function registry,
    /// so the redispatch must retain the callable itself.
    pub(crate) fn push_samewith_callable_context(&mut self, callable: Value) {
        self.samewith_context_stack
            .push(super::SamewithContext {
                name: std::borrow::Cow::Borrowed(""),
                invocant: None,
                proto_method_owner: None,
                callable: Some(callable),
                args: None,
            });
    }

    /// Pop a samewith context.
    pub(crate) fn pop_samewith_context(&mut self) {
        self.samewith_context_stack.pop();
    }
}


impl crate::runtime::dispatch_state::DispatchState {
    /// Whether ANY routine has been `.wrap`ped in this program.
    ///
    /// ADR-0110 §3.3's run-time guard: a statically linked TRIR call site must
    /// step aside for a wrapper, and a program that has never wrapped anything
    /// — every program, almost always — pays one load for the question.
    #[inline]
    pub(crate) fn any_routine_wrapped(&self) -> bool {
        // A scope routine's static prototype carries a wrap its declaration
        // puts on the routine when it registers (ADR-20879 R1): a body that
        // would skip the registration (a TRIR chunk inlining the routine)
        // steps aside too.
        crate::value::RoutineCell::any_wrapped() || self.any_scope_routine_prototype()
    }

    /// Whether a wrap may change what a compiled body computes without a call
    /// (`wrap_tables::inlined_routine_rewrapped`), or a scope routine's
    /// prototype waits for a registration a body could skip. A wrap of a
    /// routine that is *called* is no reason to refuse a body: each call asks
    /// its own callee (ADR-23783 D2).
    // Cost: O(1).
    #[inline]
    pub(crate) fn compiled_bodies_miss_a_wrap(&self) -> bool {
        super::wrap_tables::inlined_routine_rewrapped() || self.any_scope_routine_prototype()
    }

    /// Push the callsame frame for a wrapped auto-generated attribute
    /// accessor. Accessors are represented by registry metadata rather than a
    /// `MethodDef`, so they need a dedicated terminal entry after the ordinary
    /// wrapper entries. The frame shape otherwise matches
    /// [`crate::runtime::Interpreter::push_wrapped_method_dispatch_frame`].
    ///
    /// `terminal` is that trailing `DeferralEntry::Accessor` entry.
    pub(crate) fn push_wrapped_accessor_dispatch_frame(
        &mut self,
        receiver_class: &str,
        args: &[Value],
        invocant: Value,
        chain: &[(u64, Value)],
        terminal: super::DeferralEntry,
    ) {
        let arg_sources = self.pending_call_arg_sources().cloned();
        let mut remaining: Vec<super::DeferralEntry> = Vec::with_capacity(chain.len());
        for i in (0..chain.len() - 1).rev() {
            remaining.push(super::DeferralEntry::Wrapper(chain[i].1.clone()));
        }
        remaining.push(terminal);
        let dispatch_token = self.next_dispatch_token();
        self
            .method_dispatch_stack
            .push(super::MethodDispatchFrame {
                receiver_class: receiver_class.to_string(),
                invocant,
                args: args.to_vec(),
                remaining,
                rw_params: Vec::new(),
                dispatch_token,
                arg_sources,
                in_wrapper: true,
                exhausted_falls_through: false,
            });
        self.capture_handoff = Some(dispatch_token);
    }

    pub(crate) fn push_wrap_dispatch_frame(&mut self, mut frame: super::WrapDispatchFrame) {
        // ADR-0019 E9b-2: method wraps moved to `MethodDispatchFrame::remaining`
        // (`DeferralEntry::Wrapper`) — this stack now carries SUB wraps only,
        // whose `sub_id` is always a real (non-zero) sub id.
        debug_assert!(
            frame.sub_id != 0,
            "ADR-0019 E9b-2: WrapDispatchFrame is sub-only; sub_id == 0 was the retired method-wrap sentinel"
        );
        frame.dispatch_token = self.next_dispatch_token();
        self.wrap_dispatch_stack.push(frame);
    }

    /// Pop the samewith context pushed by push_method_dispatch_frame /
    /// push_method_samewith_context.
    /// Must always be called after push_method_dispatch_frame, regardless of its return value.
    pub(crate) fn pop_method_samewith_context(&mut self) {
        if self
            .metamodel_dispatch_stack
            .last()
            .is_some_and(|(depth, ..)| *depth == self.samewith_context_stack.len())
        {
            self.metamodel_dispatch_stack.pop();
        }
        self.pop_samewith_context();
    }

    /// Push a samewith context (ADR-0019 E9c-1: the single push/pop helper
    /// pair every call site funnels through, so `samewith_context_stack`'s
    /// `args` can never desync from `name`/`invocant` the way the former
    /// separate `samewith_call_args_stack` could). `args` is `None` when the
    /// caller has no original-args carrier to attach (a plain sub/proto
    /// samewith context, or a captured `gather`-body re-push) —
    /// `push_method_samewith_context` is the sole caller that passes
    /// `Some(..)`. Always pair with `pop_samewith_context`.
    pub(crate) fn push_samewith_context(
        &mut self,
        name: &str,
        invocant: Option<Value>,
        args: Option<Vec<Value>>,
    ) {
        self.push_samewith_context_named(
            std::borrow::Cow::Owned(name.to_string()),
            invocant,
            args.map(std::sync::Arc::from),
        );
    }
}

impl crate::runtime::lexical_state::LexicalState {
    pub(crate) fn our_vars_is_empty(&self) -> bool {
        self.our_table().is_empty()
    }

    /// Seeds the HLL symbols mutsu itself relies on: Rakudo's core setting
    /// reads `nqp::gethllsym("default", "SysConfig")` from a `BEGIN` block in
    /// several bootstrap-adjacent modules (e.g. `Rakudo::CORE::META`, see
    /// issue #8775) to get at `.rakudo-build-config`. Real Rakudo installs
    /// this via `nqp::bindhllsym('default', 'SysConfig', Raku::SysConfig)`
    /// during its own compiler bootstrap; mutsu has no such bootstrap phase,
    /// so it installs the same binding here, once per interpreter
    /// construction (see the call sites in `runtime_init.rs` /
    /// `runtime_thread.rs`).
    pub(crate) fn bootstrap_hll_syms(&mut self) {
        self.set_hll_sym(
            "default".to_string(),
            "SysConfig".to_string(),
            Value::make_instance(crate::sym!("Raku::SysConfig"), HashMap::new()),
        );
        // Rakudo's compiler binds the frontend it runs on, and distributions
        // branch on it (`nqp::gethllsym('Raku', 'COMPILER-FRONTEND')`, e.g.
        // Red's `todo ... if ... eq 'rakuast'`). mutsu's frontend is RakuAST
        // (ADR-10723), the value Rakudo's default frontend reports.
        self.set_hll_sym(
            "Raku".to_string(),
            "COMPILER-FRONTEND".to_string(),
            Value::str("rakuast".to_string()),
        );
    }

    /// Whether any stored `our` variable could be reached under the
    /// unqualified name `name`. A `false` answer means every
    /// package-qualified candidate for `name` is guaranteed to miss.
    ///
    /// The index is keyed by the unqualified spelling
    /// ([`crate::qualified::unqualified_part`]: sigil, if any, plus the
    /// segment after the last `::`), so it is asked with `name`'s symbol.
    // Cost: O(1) expected.
    pub(crate) fn our_var_unqualified_exists_sym(&self, name: Symbol) -> bool {
        self.our_table().has_unqualified(name)
    }
}

impl crate::runtime::type_state::TypeState {
    /// The backing store a fresh `is Array`/`is List` subclass instance gets.
    /// A `List` subclass must be backed by an immutable `List`, not an `Array`,
    /// so `.push` on one still raises `X::Immutable` as raku does.
    pub(crate) fn positional_base_storage(&mut self, class_key: &str, items: Vec<Value>) -> Value {
        if self.class_mro(class_key).iter().any(|n| *n == crate::sym!("Array")) {
            Value::real_array(items)
        } else {
            Value::array(items)
        }
    }

    /// `Array.new`'s one-argument rule, applied to an `is Array` subclass's
    /// constructor arguments.
    ///
    /// `Array.new(|c)` slurps with `+@`, so a SINGLE non-itemized Positional
    /// argument spreads into its elements: `SortedArray.new([3,2,1,4])` is four
    /// elements, exactly as `Array.new([3,2,1,4])` is. Two arguments keep each
    /// whole (`Array.new(@a, 3)` is 2 elements), an itemized `$[...]` is one
    /// value, and `List.new` -- a `**@` slurpy -- never spreads, which is why
    /// this is gated on `Array` being in the MRO rather than `List`. Same rule
    /// as `try_native_array_construct`, which the subclass path used to miss.
    pub(crate) fn positional_new_onearg_spread(
        &mut self,
        class_key: &str,
        args: Vec<Value>,
    ) -> Vec<Value> {
        if args.len() != 1 || !self.class_mro(class_key).iter().any(|n| *n == crate::sym!("Array")) {
            return args;
        }
        match args[0].view() {
            crate::value::ValueView::Array(_, kind) if !kind.is_itemized() => {
                crate::runtime::utils::value_to_list(&args[0])
            }
            crate::value::ValueView::Range(..)
            | crate::value::ValueView::RangeExcl(..)
            | crate::value::ValueView::RangeExclStart(..)
            | crate::value::ValueView::RangeExclBoth(..)
            | crate::value::ValueView::GenericRange { .. }
            | crate::value::ValueView::Seq(_)
                if !args[0].is_item_seq() =>
            {
                crate::runtime::utils::value_to_list(&args[0])
            }
            crate::value::ValueView::Hash(_)
            | crate::value::ValueView::Set(..)
            | crate::value::ValueView::Bag(..)
            | crate::value::ValueView::Mix(..)
                if !args[0].hash_is_itemized() =>
            {
                crate::runtime::utils::value_to_list(&args[0])
            }
            _ => args,
        }
    }

    pub(crate) fn is_role(&self, name: &str) -> bool {
        self.registry().roles.contains_key(name)
    }

    pub(crate) fn push_method_class(&mut self, class_name: &str) {
        self.push_method_class_sym(crate::symbol::Symbol::intern(class_name), None);
    }

    /// [`Self::push_method_class`] for a caller that already holds the owner's
    /// interned name, and possibly its role-ness (`None` leaves it to be asked
    /// lazily by the first attribute access that needs it).
    pub(crate) fn push_method_class_sym(
        &mut self,
        class_name: crate::symbol::Symbol,
        is_role: Option<bool>,
    ) {
        self
            .method_class_stack
            .push(super::MethodClassFrame::new(class_name, is_role));
    }

    pub(crate) fn pop_method_class(&mut self) {
        self.method_class_stack.pop();
    }

    /// Borrowing form of [`crate::runtime::type_state::TypeState::method_class_stack_top`]. The attribute cell-key
    /// resolution consults this on every `$!x` read, where the owned clone was a
    /// per-access heap allocation.
    pub(crate) fn method_class_stack_top_str(&self) -> Option<&'static str> {
        self
            .method_class_stack
            .last()
            .map(|f| f.name.as_str())
    }

    /// The running method's owner as an interned symbol.
    pub(crate) fn method_class_stack_top_sym(&self) -> Option<crate::symbol::Symbol> {
        self.method_class_stack.last().map(|f| f.name)
    }

    /// Whether the running method's owner is a role, memoized on the frame so
    /// the per-access attribute paths do not take the registry lock per read.
    // Cost: O(1) after the frame's first ask; the first ask is one registry probe.
    pub(crate) fn method_class_top_is_role(&self) -> bool {
        let Some(frame) = self.method_class_stack.last() else {
            return false;
        };
        match frame.is_role.get() {
            1 => false,
            2 => true,
            _ => {
                let answer = self.is_role(frame.name.as_str());
                frame.is_role.set(if answer { 2 } else { 1 });
                answer
            }
        }
    }

    pub(crate) fn has_any_wrap_chains(&self) -> bool {
        self.registry().has_any_method_wrap_chains()
    }

    /// Get method-level wrap chain for a specific candidate.
    pub(crate) fn get_method_wrap_chain(
        &self,
        class_name: &str,
        method_name: &str,
        candidate_idx: usize,
    ) -> Option<Vec<(u64, Value)>> {
        self.registry()
            .method_wrap_chain(class_name, method_name, candidate_idx)
    }

    /// Find the candidate index for a method definition in its class.
    pub(crate) fn find_method_candidate_index(
        &self,
        class_name: &str,
        method_name: &str,
        method_def: &super::MethodDef,
    ) -> Option<usize> {
        // No user-code re-entry here, so a let-bound guard is safe.
        let registry = self.registry();
        let defs = registry.user_method_overloads(class_name, method_name)?;
        // Fast path: a resolved MethodDef is a clone of a registry entry, so
        // its body Arc points at the same allocation — pointer identity finds
        // the candidate without traversing any AST. The structural-fingerprint
        // scan below (which Debug-traverses every candidate's whole body)
        // remains only as a fallback for defs rebuilt with a fresh body Arc
        // (e.g. on-demand recompilation).
        if let Some(idx) = defs
            .iter()
            .position(|d| std::sync::Arc::ptr_eq(&d.body, &method_def.body))
        {
            return Some(idx);
        }
        let target_fp = crate::ast::function_body_fingerprint(
            &method_def.params,
            &method_def.param_defs,
            &method_def.body,
        );
        defs.iter().position(|d| {
            crate::ast::function_body_fingerprint(&d.params, &d.param_defs, &d.body) == target_fp
        })
    }

    pub(crate) fn class_composed_roles(&self, class_name: &str) -> Option<Vec<String>> {
        self.registry()
            .class_composed_roles
            .get(class_name)
            .cloned()
    }

    pub(crate) fn get_role_def(&self, role_name: &str) -> Option<super::RoleDef> {
        if let Some(def) = self.registry().roles.get(role_name) {
            return Some(super::RoleDef::clone(def));
        }
        // An individual candidate's declaration-site key (`R\0<role-id>`, see
        // `types/role_candidate.rs`) resolves to its group's definition.
        let (group, _) = self.role_candidate_group(role_name)?;
        self.registry().roles.get(&group).map(|r| super::RoleDef::clone(r))
    }

    pub(crate) fn class_role_param_bindings(
        &self,
        class_name: &str,
    ) -> Option<rustc_hash::FxHashMap<String, Value>> {
        self.registry()
            .class_role_param_bindings
            .get(class_name)
            .cloned()
    }
}

#[cfg(test)]
mod func_multi_cache_generation_tests {
    use super::*;

    // ADR-0019 Phase F box F5: `func_multi_resolve_cache`/`func_multi_type_cacheable`
    // used to depend entirely on the eager clear in `invalidate_method_dispatch_caches`,
    // which only ~7 of the ~20 `fn_resolve_gen`-bumping sites called -- a fresh multi-sub
    // candidate registered at one of the other sites (e.g. `require`, `EVAL`) could leave
    // a stale resolved candidate or a stale cacheable/uncacheable verdict cached under the
    // old name (#9073). Every entry now carries the map generation it was last confirmed
    // under and the generation of its own family (ADR-12529 §2.4): a read under another
    // map generation is served only while no key of the family's base name changed.
    #[test]
    fn entries_are_served_only_while_their_family_is_unchanged() {
        let mut i = Interpreter::new();
        let pkg = crate::sym!("GLOBAL");
        let name = crate::sym!("f");
        let key = (pkg, name, vec![crate::sym!("Int")]);
        let base = i.caches.fn_resolve_gen;
        let fam = i.dispatch.fn_family_gens.of_name(name);
        i.caches
            .func_multi_type_cacheable
            .insert(base, base, || fam, (pkg, name), true);
        i.caches
            .func_multi_resolve_cache
            .insert(base, base, || fam, key.clone(), None);
        assert_eq!(
            i.caches
                .func_multi_type_cacheable
                .get(base, &(pkg, name), || fam),
            Some(true)
        );

        // Another family's registration moves the map generation only.
        i.dispatch.fn_family_gens.bump(crate::sym!("g"));
        i.caches.fn_resolve_gen += 1;
        let moved = i.caches.fn_resolve_gen;
        let fam_now = i.dispatch.fn_family_gens.of_name(name);
        assert_eq!(fam_now, fam);
        assert!(
            i.caches
                .func_multi_resolve_cache
                .get(moved, &key, || fam_now)
                .is_some()
        );

        // A candidate of `f` itself (e.g. `require`/`EVAL`) bumps its family.
        i.dispatch.fn_family_gens.bump(name);
        i.caches.fn_resolve_gen += 1;
        let moved = i.caches.fn_resolve_gen;
        let fam_now = i.dispatch.fn_family_gens.of_name(name);
        assert_eq!(
            i.caches
                .func_multi_type_cacheable
                .get(moved, &(pkg, name), || fam_now),
            None
        );
        assert!(
            i.caches
                .func_multi_resolve_cache
                .get(moved, &key, || fam_now)
                .is_none()
        );

        // The wholesale invalidation drops them for every generation.
        i.invalidate_fn_resolution();
        assert!(
            i.caches
                .func_multi_resolve_cache
                .get(base, &key, || fam)
                .is_none()
        );
    }

    #[test]
    fn func_multi_dispatch_type_cacheable_self_refreshes() {
        let mut i = Interpreter::new();
        let pkg = crate::sym!("GLOBAL");
        let name = crate::sym!("f");
        // Seed a wrong verdict directly (bypassing the real scan) to prove the
        // read path recomputes it once the family moved rather than trusting it.
        let base = i.caches.fn_resolve_gen;
        let fam = i.dispatch.fn_family_gens.of_name(name);
        i.caches
            .func_multi_type_cacheable
            .insert(base, base, || fam, (pkg, name), true);
        i.dispatch.fn_family_gens.bump(name);
        i.caches.fn_resolve_gen += 1;
        // `f` has no registered candidates at all, so a fresh scan answers `false`
        // (not multi). If the stale `true` entry survived, this would wrongly
        // return `true` instead.
        assert!(!i.func_multi_dispatch_type_cacheable(pkg, name, "f"));
    }
}
