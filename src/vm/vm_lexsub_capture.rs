//! A named sub's code object captures the activation that declared it
//! (ADR-12529 phase 3, #12692).
//!
//! Rakudo re-closures a `sub` on every entry of the block that declares it
//! (`capturelex`), so `&g` taken in one iteration of a loop body, or in one
//! call of a `.map` callback, keeps that iteration's lexicals:
//!
//! ```raku
//! my @r = (1, 2).map(-> $v { my $q = $v; sub g { $q }; &g });
//! say @r.map({ $_() });   # (1 2)
//! ```
//!
//! mutsu read such a sub's free variables by name at the call, through
//! stores keyed by the sub's name (ADR-0024's unit-lexical buckets,
//! mutsu#9111's per-activation aliases, the latest-activation cells), and a
//! block activation binds none of them per activation, so every `&g` answered
//! with the latest iteration's `$q`.
//!
//! Here the code object a `&g` read builds in the declaring code holds that
//! activation's cells for the sub's free variables -- boxed in place, as an
//! escaping closure's are (ADR-0018) -- and is marked
//! ([`crate::env::Env::mark_activation_capture`]). Calling it links the sub's
//! frame capture-first through the static link
//! (`call_compiled_closure_with_topic`), so a free variable resolves in the
//! declaring activation, past the callers, and the by-name stores step aside
//! for every name the capture binds (`unit_lexical_slot`). Nothing is looked
//! up through the caller chain to find the activation.

use super::*;
use crate::opcode::LexsubOrigin;

/// One routine of the declaring code, as a capture of its activation is built
/// (`Interpreter::capture_lexsub_activation_in`).
struct LexsubCapture {
    name: Symbol,
    /// The finished capture; before that, the cell a sibling cycle's back
    /// edge is bound to, if one was needed.
    value: Option<Value>,
}

impl LexsubCapture {
    // Cost: O(1).
    fn finish(&mut self, captured: &Value) {
        self.value = Some(captured.clone());
    }
}

impl Interpreter {
    /// Fill the upvalues of the closure `cc` that `code` is creating for the
    /// block-declared routines it names (`CompiledCode::lexsub_refs`,
    /// ADR-12529 phase 2), and return each `&g` binding the closure ends up
    /// with. A routine `code` itself declares gets the code object of this
    /// activation's routine, which closes over this activation as a `&g` read
    /// here does; one `code` only hands on already holds the binding
    /// `capture_upvalues` took from this frame's own upvalues. A routine this
    /// interpreter cannot resolve leaves its entry empty, and the closure's
    /// call resolves by name.
    ///
    /// The closure also carries the returned bindings in its captured env: a
    /// runtime recompile of its body (the inline `map` path, which can run
    /// after this frame returned) has no upvalue array and reads `&g` by name.
    // Cost: O(r * (p + u) + capture), r = `cc`'s refs, p = `code`'s routine
    // declarations, u = `cc`'s upvalues; only for a closure that names a
    // block-declared routine.
    pub(super) fn bind_lexsub_upvalues(
        &mut self,
        code: &CompiledCode,
        cc: &CompiledCode,
        upvalues: &mut [Option<Value>],
    ) -> Vec<(Symbol, Value)> {
        let mut bound = Vec::new();
        for &name in &cc.lexsub_refs {
            // A routine only an `EVAL` in the closure can name has no upvalue:
            // the closure's env is where the unit finds it.
            let amp = crate::runtime::dispatch_key::amp_sym(name);
            let upvalue = cc.upvalue_syms.iter().position(|s| *s == amp);
            let mut unread = None;
            let entry = match upvalue.and_then(|i| upvalues.get_mut(i)) {
                Some(entry) => entry,
                None => &mut unread,
            };
            // A mainline block's frame-lexical routine (ADR-20766): the
            // closure's chunk names the very routine, which the first plan
            // of the name in the declaring code need not be.
            let origin = cc.lexsub_origin(name);
            if let Some(r) = cc.lexical_routine(name)
                && let Some(def) = self
                    .lexicals
                    .frame_lexical_routines
                    .get(&r)
                    .and_then(|t| t.def.clone())
            {
                let val = self.sub_value_from_function_def((*def).clone());
                *entry = Some(self.capture_lexsub_activation(code, val));
            } else if origin == LexsubOrigin::Outer {
                // Of a scope around `code`, which hands the binding on.
            } else if code.sub_decl_plans_named(name).next().is_some() {
                match self.declared_lexsub_binding(code, name, origin) {
                    Some(val) => *entry = Some(val),
                    None => continue,
                }
            } else if let Some(val) = self.declared_lexsub_binding(code, name, origin) {
                *entry = Some(val);
            }
            // An `our sub` of a block holds the block's routines itself.
            if entry.is_none() && code.is_routine {
                *entry = self.enclosing_lexsub_binding(code, name);
            }
            // So does a closure in the default of a parameter, whose caller's
            // env can have another routine of the name.
            if code.in_signature
                && let Some(held) = self.enclosing_lexsub_binding(code, name)
            {
                *entry = Some(held);
            }
            // The statements of a class body are chunks of their own, so the
            // one that makes the closure does not declare the body's routine.
            if entry.is_none() && !code.is_routine && !self.current_package_is_global() {
                let own = crate::qualified::qualified(self.current_package_sym(), name);
                let val = self.resolve_code_var_unshadowed(own.as_str());
                if matches!(val.view(), ValueView::Sub(_)) {
                    *entry = Some(val);
                }
            }
            // A body compiled at run time (the inline `map` path) runs without
            // the upvalue array it would hand on from; the binding then lives
            // in the env its closure carries. So does the `my &g` around an
            // `EVAL`, in the cell it shares with the unit's code.
            if entry.is_none()
                && let Some(val) = self.env().get_sym(amp)
                && matches!(val.view(), ValueView::Sub(_) | ValueView::ContainerRef(_))
            {
                *entry = Some(val.clone());
            }
            if let Some(val) = entry {
                bound.push((amp, val.clone()));
            }
        }
        bound
    }

    /// The binding of the routine or token `name` that the running `code`
    /// declares itself, closing over this activation; `None` when it declares
    /// none, or none that resolves here. `origin` tells a `multi` from a plain
    /// routine of the name in another block.
    // Cost: O(p + capture), p = `code`'s routine declarations.
    pub(super) fn declared_lexsub_binding(
        &mut self,
        code: &CompiledCode,
        name: Symbol,
        origin: LexsubOrigin,
    ) -> Option<Value> {
        // The unit's own routine can still be deferred here (a cache-served
        // module's `token` that mentions it is declared first).
        if code.sub_decl_plans_named(name).next().is_some() {
            self.materialize_pending_base(crate::runtime::function_table_pending::pending_base_of(
                name,
            ));
        }
        // Sibling blocks can each declare the name, one as a frame lexical and
        // another in the registry (#24332). A registered routine is there only
        // while its own scope runs, so it is the one meant.
        let of_multi = origin == LexsubOrigin::Multi;
        let registered = code.sub_decl_plans_named(name).find(|plan| {
            !of_multi
                && plan.frame_lexical.is_none()
                && self.activation_routine_value(plan).is_some()
        });
        if let Some(plan) = registered.or_else(|| code.sub_decl_plans_named(name).next()) {
            let val = match self.activation_routine_value(plan) {
                _ if of_multi => self.resolve_declared_family(name.as_str()),
                Some(val) => val,
                None => self.resolve_code_var_unshadowed(name.as_str()),
            };
            return matches!(val.view(), ValueView::Sub(_))
                .then(|| self.capture_lexsub_activation(code, val));
        }
        if code.token_decl_plans.iter().any(|p| p.name == name) {
            // A block's `my token` (#21762): its Regex, which the block
            // exit removes from the token registry.
            let val = self.resolve_code_var_unshadowed(name.as_str());
            return (!val.is_nil()).then_some(val);
        }
        None
    }

    /// The binding a regex literal evaluated by `code` holds for the routine
    /// `&name` of the scopes around it (`LEXSUB_BINDING`): this frame's own
    /// declaration, else the binding the frame holds itself.
    // Cost: as `declared_lexsub_binding`, plus O(u + d), u = `code`'s
    // upvalues, d = env depth.
    pub(crate) fn regex_lexsub_binding(
        &mut self,
        code: &CompiledCode,
        amp: Symbol,
    ) -> Option<Value> {
        let name = amp.with_str(|n| Symbol::intern(n.trim_start_matches('&')));
        if let Some(val) = self.declared_lexsub_binding(code, name, LexsubOrigin::Own) {
            return Some(val);
        }
        let upvalue = code
            .upvalue_syms
            .iter()
            .position(|s| *s == amp)
            .and_then(|i| self.upvalues.get(i).cloned().flatten());
        let held = || {
            code.is_routine
                .then(|| self.enclosing_lexsub_binding(code, name))
                .flatten()
        };
        upvalue
            .or_else(held)
            .or_else(|| self.env().get_sym(amp).cloned())
            .map(|val| val.deref_container())
            .filter(|val| !val.is_nil())
            // A named sub called where it is declared holds no bindings: the
            // rule is one of the scope that still runs.
            .or_else(|| self.scoped_rule_value(name.as_str()))
    }

    /// Bind `&name` in the env for each routine of the running `code` that a
    /// default of the attributes `decls` calls, for the registration of their
    /// type to capture (`capture_attr_decl_lexicals`). What the names meant
    /// goes to `hidden`: a binding that stayed would answer the name for the
    /// scopes further in, which can have a routine of their own.
    // Cost: O(a * r) and a binding each, a = `decls`, r = routines they call.
    pub(super) fn bind_attr_default_lexsubs(
        &mut self,
        code: &CompiledCode,
        decls: &[(Symbol, crate::opcode::CompiledAttrDecl)],
        hidden: &mut super::vm_outer_types::HiddenTypes,
    ) {
        for (_, decl) in decls {
            let Some(crate::opcode::DeclTraitArg::Compiled(chunk)) = &decl.default else {
                continue;
            };
            for name in &chunk.code.lexsub_refs {
                let val = match chunk.code.lexsub_origin(*name) {
                    LexsubOrigin::Outer => self
                        .enclosing_lexsub_binding(code, *name)
                        // A sub reaches the rules around it by name.
                        .or_else(|| self.scoped_rule_value(name.as_str())),
                    origin => self.declared_lexsub_binding(code, *name, origin),
                };
                if let Some(val) = val {
                    let amp = crate::runtime::dispatch_key::amp_sym(*name);
                    if !hidden.iter().any(|(key, _)| *key == amp) {
                        hidden.push((amp, self.env().get_sym(amp).cloned()));
                    }
                    self.env_mut().insert_sym(amp, val);
                }
            }
        }
    }

    /// The bindings of the running `code`'s routines, and of the code
    /// variables among its `slots`, that the rule `patterns` mention, and the
    /// routines of its type that are `hiding` such a variable, with the list
    /// that says so (`regex_routines_key`), for the rule's captured scope. A routine of the program scope needs none.
    // Cost: O((r + s) * p) and a binding per routine mentioned, r = the
    // routines `code` declares or holds, s = `slots`, p = the patterns' length.
    pub(crate) fn token_lexsub_bindings(
        &mut self,
        code: &CompiledCode,
        patterns: &[String],
        slots: &[(Symbol, u32)],
        hiding: &[(Symbol, Value)],
    ) -> Vec<(String, Value)> {
        let mentions = |name: &str| {
            patterns
                .iter()
                .any(|p| p.contains(['{', '(', '<']) && crate::ast_visit::contains_word(p, name))
        };
        let mut names: Vec<Symbol> = Vec::new();
        for name in code
            .sub_decl_plans
            .iter()
            .map(|p| p.name)
            .chain(code.lexical_rule_names())
            .chain(code.lexsub_refs.iter().copied())
        {
            if !names.contains(&name) && name.with_str(mentions) {
                names.push(name);
            }
        }
        let mut entries = Vec::new();
        let mut list = String::new();
        for (amp, routine) in hiding {
            if amp.with_str(|name| mentions(&name[1..])) {
                Self::add_regex_routine(&mut list, amp.as_str());
                entries.push((amp.as_str().to_string(), routine.clone()));
            }
        }
        for &(amp, slot) in slots {
            let called = amp.with_str(|n| {
                n.strip_prefix('&').is_some_and(|n| {
                    n.starts_with(|c: char| c.is_alphabetic() || c == '_') && mentions(n)
                })
            });
            if !called {
                continue;
            }
            self.box_decl_local_cell_any_sigil(code, slot as usize);
            if let Some(val) = self.locals.get(slot as usize).filter(|val| !val.is_nil()) {
                Self::add_regex_routine(&mut list, amp.as_str());
                entries.push((amp.as_str().to_string(), val.clone()));
            }
        }
        for name in names {
            let amp = crate::runtime::dispatch_key::amp_sym(name);
            if entries.iter().any(|(bound, _)| bound == amp.as_str()) {
                continue;
            }
            if let Some(val) = self.regex_lexsub_binding(code, amp)
                && !routine_is_program_scoped(&val)
            {
                Self::add_regex_routine(&mut list, amp.as_str());
                entries.push((amp.as_str().to_string(), val));
            }
        }
        if !entries.is_empty() {
            entries.push((
                Self::regex_routines_key().resolve().to_string(),
                Value::str(list),
            ));
        }
        entries
    }

    /// Bind `&name` in the env for each routine the running `code` declares in
    /// the scope of its `EVAL` call `site`, closing over this activation: the
    /// closures of the `EVAL`'s unit capture them from there. Answers each name
    /// bound and what this frame's own tier held under it
    /// ([`Self::exec_eval_site`]).
    // Cost: O(r * p + capture), r = the scope's routines, p = `code`'s routine
    // declarations.
    fn bind_eval_site_lexsubs(
        &mut self,
        code: &CompiledCode,
        site: u32,
    ) -> Vec<(Symbol, Option<Value>)> {
        let mut bound = Vec::new();
        let Some(scope) = code.eval_scopes.get(site as usize) else {
            return bound;
        };
        for &name in &scope.routines {
            let Some(plan) = code.sub_decl_plans_named(name).next() else {
                // An `our sub` of a block holds the block's routines.
                if code.is_routine
                    && let Some(val) = self.enclosing_lexsub_binding(code, name)
                {
                    bound.push(self.bind_for_eval(name, val));
                } else if !code.lexsub_refs.contains(&name)
                    && let Some(val) = self.routine_past_variable(name.as_str())
                {
                    bound.push(self.bind_for_eval(name, val));
                }
                continue;
            };
            let val = self.resolve_code_var_unshadowed(name.as_str());
            // A `use` of a block around the call shadows the routine: that
            // import is bound already, in the scope the `use` belongs to.
            if self
                .activation_routine_value(plan)
                .is_some_and(|own| !runs_same_routine(&own, &val))
            {
                continue;
            }
            if matches!(val.view(), ValueView::Sub(_)) {
                let val = self.capture_lexsub_activation(code, val);
                bound.push(self.bind_for_eval(name, val));
            }
        }
        self.bind_package_code_variables(code, scope, &mut bound);
        bound
    }

    /// The part of [`Self::bind_eval_site_lexsubs`] for the `my &f` among the
    /// names of the site's `scope` that stand in a package body or at the unit's top:
    /// the running sub reads those from a store of theirs, not from the env.
    /// Not for one that a routine of a nearer scope hides.
    // Cost: O(n + c * r), n = `names`, c = the code variables among them, r =
    // the site's routines: a few probes for each code variable.
    fn bind_package_code_variables(
        &mut self,
        code: &CompiledCode,
        scope: &crate::opcode::EvalScope,
        bound: &mut Vec<(Symbol, Option<Value>)>,
    ) {
        let names = &scope.names;
        // Sorted, and no other sigil stands between two names with a `&`.
        let first = names.partition_point(|name| name.as_str() < "&");
        for name in names[first..].iter().take_while(|n| n.starts_with('&')) {
            if !crate::env::is_plain_user_lexical(name)
                || self.find_local_slot(code, name).is_some()
                || scope.routines.iter().any(|sub| sub.as_str() == &name[1..])
            {
                continue;
            }
            let amp = Symbol::intern(name);
            if code.is_routine_scoped_free(amp) || code.eval_routine_scoped_names.contains(&amp) {
                continue;
            }
            if self.package_sub_hides(amp) {
                continue;
            }
            let Some(held) = self
                .unit_scope_lexical(name, Some(amp))
                .or_else(|| self.package_scope_lexical_in(code, name))
            else {
                continue;
            };
            let in_env = self.env().get_sym(amp);
            if !held.is_nil() && in_env.is_none_or(|v| v.nanbox_bits() != held.nanbox_bits()) {
                bound.push(self.bind_for_eval(Symbol::intern(&name[1..]), held));
            }
        }
    }

    /// Whether a package around the running code declares a `sub f` nearer than
    /// the `my &f` named `amp` that a package body or the file has.
    // Cost: O(d) probes, d = depth of the running package.
    fn package_sub_hides(&self, amp: Symbol) -> bool {
        let name = amp.as_str();
        let declares = |package: Symbol| {
            let holds = |table: &crate::runtime::PackageLexicals| {
                table
                    .get(package.as_str())
                    .is_some_and(|names| names.contains_key(name))
            };
            holds(&self.lexicals.unit_lexicals.read())
                || holds(&self.lexicals.package_lexicals.read())
        };
        crate::qualified::package_ancestors(self.current_package_sym())
            .take_while(|package| !crate::qualified::is_global_package(*package))
            .take_while(|package| !declares(*package))
            .any(|package| {
                let routines = self.types.routines();
                routines.has_declared_function(package.as_str(), &name[1..])
            })
    }

    // Cost: O(1).
    fn bind_for_eval(&mut self, name: Symbol, val: Value) -> (Symbol, Option<Value>) {
        let amp = crate::runtime::dispatch_key::amp_sym(name);
        let env = self.env_mut();
        let held = env.remove_overlay_sym(amp);
        env.insert_sym(amp, val);
        (amp, held)
    }

    /// Run the `EVAL` call after `ip` with the routines of its scope bound by
    /// name. The bindings end with the call: a sub of an inner block that
    /// declares a routine of the name reads its own. Answers the next `ip`.
    // Cost: as `bind_eval_site_lexsubs` and `bind_rebound_code_variables_for_eval`,
    // plus the call when it bound something.
    pub(super) fn exec_eval_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        site: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<usize, RuntimeError> {
        // `::($n)` looks up a type mostly, which no routine hides.
        let next = code.ops.get(ip + 1);
        let looks_up = matches!(
            next,
            Some(OpCode::IndirectTypeLookup { .. } | OpCode::SymbolicDeref { .. })
        );
        if matches!(next, Some(OpCode::IndirectTypeLookup { .. }))
            && !self
                .stack
                .last()
                .is_some_and(|name| name.to_string_value().starts_with('&'))
        {
            return Ok(ip + 1);
        }
        let bound = self.bind_eval_site_lexsubs(code, site);
        if !looks_up {
            self.bind_rebound_code_variables_for_eval(code);
            self.eval.site = Some((std::ptr::from_ref(code) as usize, site));
        }
        let mut next_ip = ip + 1;
        if bound.is_empty() {
            return Ok(next_ip);
        }
        // A context mark can stand between the site and its call or look-up.
        let result = loop {
            let is_last = matches!(
                code.ops[next_ip],
                OpCode::IndirectTypeLookup { .. }
                    | OpCode::SymbolicDeref { .. }
                    | OpCode::CallFunc { .. }
                    | OpCode::CallFuncNamed { .. }
                    | OpCode::CallMethod { .. }
                    | OpCode::CallMethodMut { .. }
            );
            let ran = self.exec_one_single(
                code,
                &mut next_ip,
                compiled_fns,
                crate::vm::vm_poll::DispatchPolls::enter(code),
            );
            if is_last || ran.is_err() {
                break ran;
            }
        };
        let env = self.env_mut();
        for (amp, held) in bound {
            env.remove_overlay_sym(amp);
            if let Some(held) = held {
                env.insert_sym(amp, held);
            }
        }
        result.map(|()| next_ip)
    }

    /// Whether a `&name` in the env is not the routine `name` around the
    /// running `code` but its caller's: a routine called by its registry name
    /// is not linked to the scope that declared it.
    // Cost: O(r + d), r = `code`'s lexsub refs, d = env depth.
    pub(super) fn lexsub_env_binding_is_callers(&self, code: &CompiledCode, name: Symbol) -> bool {
        code.is_routine
            && code.lexsub_refs.contains(&name)
            && !self
                .env()
                .frame_capture_holds(crate::runtime::dispatch_key::amp_sym(name))
    }

    /// The binding of the enclosing scope's routine `name` that a chunk run
    /// without an upvalue array (an `EVAL`'s unit, a `gather` body) finds in
    /// its env; `None` when `code` reads no such routine.
    // Cost: O(r + d), r = `code`'s lexsub refs, d = env depth.
    pub(crate) fn enclosing_lexsub_binding(
        &self,
        code: &CompiledCode,
        name: Symbol,
    ) -> Option<Value> {
        if !code.lexsub_refs.contains(&name) {
            return None;
        }
        let amp = crate::runtime::dispatch_key::amp_sym(name);
        // An `our sub` of a block holds the block's routines as it holds its
        // variables (`lexsub_alias_cell`), for its signature too.
        if (code.is_routine || code.in_signature)
            && let Some(own) = amp.with_str(|n| self.lexsub_alias_slot_sym(n, Some(amp)))
        {
            let own = own.deref_container();
            return is_routine_binding(&own).then_some(own);
        }
        if self.lexsub_env_binding_is_callers(code, name) {
            return None;
        }
        let val = self.env().get_sym(amp)?.deref_container();
        is_routine_binding(&val).then(|| val.clone())
    }

    /// Whether the call at `code` of the enclosing scope's routine `name`
    /// reaches, through its `binding`, the very routine a by-name call of
    /// `name` runs now: one outside every routine (a unit's own `sub`) that
    /// closes over no block's activation and is still registered. The by-name call
    /// then answers it, with its caches and the unit's variables linked.
    // Cost: O(1) for a name the compiler resolved to no enclosing routine;
    // else O(r + d), r = `code`'s lexsub refs, d = env depth.
    pub(super) fn lexsub_binding_is_the_named_routine(
        &self,
        code: &CompiledCode,
        name_idx: u32,
        binding: &super::vm_call_func_ops::CodeVarBinding,
    ) -> bool {
        use super::vm_call_func_ops::CodeVarBinding;
        if code.lexsub_refs.is_empty() {
            return false;
        }
        let name = code.const_sym(name_idx);
        let bound = match binding {
            _ if !code.lexsub_refs.contains(&name) => None,
            CodeVarBinding::Upvalue(index) => self.code_var_upvalue(code, *index, name_idx),
            CodeVarBinding::Bound(value) => Some(value.clone()),
            _ => None,
        };
        // A method has no upvalues: what its class captured is in its env.
        let held = || {
            matches!(binding, CodeVarBinding::Upvalue(_))
                .then(|| {
                    self.env()
                        .get_sym(crate::runtime::dispatch_key::amp_sym(name))
                })
                .flatten()
                .map(Value::deref_container)
        };
        let Some(bound) = bound.or_else(held) else {
            return false;
        };
        let ValueView::Sub(data) = bound.view() else {
            return false;
        };
        let Some(own) = data
            .compiled_routine
            .as_ref()
            .filter(|cf| cf.code.outer_is_unit)
        else {
            return false;
        };
        // The unit's own routine has one activation around it, which a by-name
        // call is linked to.
        let of_activation = data.env.is_activation_capture()
            && !crate::runtime::block_routine_shadow::is_unit_level_routine(&own.code);
        if of_activation || name.with_str(|n| self.env().frame_activation_binds_routine(n)) {
            return false;
        }
        // In the package of a class its own routine comes first, and then that
        // of the program.
        let package = self.current_package_sym();
        let routines = self.types.routines();
        let named = |package| {
            routines
                .functions
                .get(&crate::qualified::qualified(package, name))
        };
        let of_program = package != data.package
            && crate::qualified::is_global_package(data.package)
            && !crate::qualified::is_qualified(package);
        named(package)
            .or_else(|| of_program.then(|| named(data.package)).flatten())
            .is_some_and(|def| {
                def.compiled
                    .get::<crate::compiled_lazy::RoutineBody>()
                    .is_some_and(|body| Arc::ptr_eq(&body.get().code, &own.code))
            })
    }

    /// The code object of the plain `sub` that `plan` registered in the
    /// current package just now, read straight from the registry key the
    /// registration installed, without the generic `&name` resolver's
    /// pseudo-package, alias, multi and proto probes (#13049). `None` when the
    /// routine is not a plain registry entry of this package (a `multi`, a
    /// frame-lexical `my sub`, a qualified or computed name, or one nothing
    /// installed); the caller then resolves by name.
    // Cost: O(d), d = the size of the routine's signature (the code object copies it).
    fn activation_routine_value(&self, plan: &crate::opcode::CompiledSubDeclPlan) -> Option<Value> {
        // A frame-lexical routine (ADR-0113, and a mainline block's own
        // routine, ADR-20766) is in no registry: its code object is built
        // from the definition the declaration derived.
        if let Some(r) = plan.frame_lexical {
            let def = self.lexicals.frame_lexical_routines.get(&r)?.def.as_ref()?;
            return Some(self.sub_value_from_function_def((**def).clone()));
        }
        if plan.multi || plan.name_chunk.is_some() || plan.name.with_str(|n| n.contains(':')) {
            return None;
        }
        let key = crate::qualified::qualified(self.current_package_sym(), plan.name);
        let def = self.types.routines().functions.get(&key)?.clone();
        Some(self.sub_value_from_function_def((*def).clone()))
    }

    /// Whether the registry holds the routine of `plan` under its name, and not
    /// that of another scope.
    // Cost: O(1).
    fn is_registered_routine_of(&self, plan: &crate::opcode::CompiledSubDeclPlan) -> bool {
        let key = crate::qualified::qualified(self.current_package_sym(), plan.name);
        self.types
            .routines()
            .functions
            .get(&key)
            .is_some_and(|def| def.body_fingerprint() == plan.routine_metadata.body_fingerprint)
    }

    /// The plain operator sub `name` that an open block of the running code
    /// declares.
    // Cost: O(p), p = the code's declarations of `name`, plus its code object.
    pub(crate) fn own_active_operator(&self, name: &str) -> Option<Value> {
        let code = self.running_code()?;
        let plan = code
            .sub_decl_plans_named(Symbol::lookup(name)?)
            .find(|plan| !plan.multi && self.is_registered_routine_of(plan))?;
        let key = crate::qualified::qualified(self.current_package_sym(), plan.name);
        let def = self.types.routines().functions.get(&key)?.clone();
        Some(self.sub_value_from_function_def((*def).clone()))
    }

    /// The slot of `code` that holds the free variable `var` of `routine`, a
    /// routine `name` it declares (`CompiledSubDeclPlan::free_var_decl_slots`).
    /// Where the declarations of that name in `code` see different ones, the
    /// slot is that of the declaration `routine` was made from; `None` when
    /// that is not known, or no declaration has one.
    // Cost: O(p * v), p = `code`'s declarations of `name`, v = their free
    // variables; plus a code object per declaration when they differ.
    fn declared_free_var_slot(
        &self,
        code: &CompiledCode,
        routine: &Value,
        name: Symbol,
        var: Symbol,
    ) -> Option<usize> {
        let slot_in = |plan: &crate::opcode::CompiledSubDeclPlan| {
            plan.free_var_decl_slots
                .iter()
                .find(|(sym, _)| *sym == var)
                .map(|&(_, slot)| slot as usize)
        };
        let mut slots = code.sub_decl_plans_named(name).filter_map(slot_in);
        let slot = slots.next()?;
        if slots.all(|s| s == slot) {
            return Some(slot);
        }
        code.sub_decl_plans_named(name)
            .filter(|plan| {
                self.activation_routine_value(plan)
                    .is_some_and(|own| runs_same_routine(&own, routine))
                    && (plan.frame_lexical.is_some() || self.is_registered_routine_of(plan))
            })
            .find_map(slot_in)
    }

    /// Whether the innermost routine running is a `sub` or `method` without a
    /// name, whose frame holds what it captured where it was created.
    // Cost: O(b), b = block frames above the routine's.
    fn in_anonymous_routine(&self) -> bool {
        self.routine_stack()
            .iter()
            .rev()
            .find(|frame| !frame.is_block)
            .is_some_and(|frame| frame.name == crate::symbol::wk::anon_routine())
    }

    /// `val`, the code object the declaring `code` just resolved for its own
    /// nested sub `name`, as a capture of the running activation: each free
    /// variable of the sub that is a local of `code` is boxed into a shared
    /// cell in place and bound in the capture. `val` unchanged when the sub
    /// has none (it reads nothing of this activation).
    // Cost: O(f * l), f = the sub's free variables, l = `code`'s locals; only
    // for a `&name` read of a sub the running code declares.
    pub(super) fn capture_lexsub_activation(&mut self, code: &CompiledCode, val: Value) -> Value {
        let mut building: Vec<LexsubCapture> = Vec::new();
        self.capture_lexsub_activation_in(code, val, &mut building)
    }

    /// [`Self::capture_lexsub_activation`], also binding the sibling routines
    /// of the same declaring code that the sub's body calls by bare name
    /// (#13037): `sub a1 { b1() }; sub b1 { ... }` in a loop body, with `a1`
    /// called from a closure after the iteration ended. `a1`'s body is a named
    /// routine body, so its `b1()` is a by-name call, and the registry holds
    /// only the latest activation's `b1` (none once the block exited). The
    /// capture binds `&b1`, and a by-name call in a frame linked to the
    /// capture calls that binding (`Env::frame_activation_binds_routine`).
    /// Each sibling's binding is a
    /// capture of this activation, made once: `building` holds the routines
    /// captured so far. A sibling cycle (`ev` and `od` calling each other) binds
    /// its back edge to a cell that receives the routine's capture once it is
    /// built.
    // Cost: O(s * (k + s + f * l)) per routine captured, s = `code`'s routine
    // declarations, k = the sub's constants, f = its free variables, l =
    // `code`'s locals; each sibling is captured once.
    fn capture_lexsub_activation_in(
        &mut self,
        code: &CompiledCode,
        val: Value,
        building: &mut Vec<LexsubCapture>,
    ) -> Value {
        let mut data = match val.view() {
            ValueView::Sub(data) => data.clone(),
            _ => return val,
        };
        let Some(cf) = data.compiled_routine.clone() else {
            return val;
        };
        let mut cells: Vec<(Symbol, Value)> = Vec::new();
        // Under the static-outer latch the capture is the declaring scope's
        // whole static view, each name at the slot that scope binds it in
        // (ADR-12529 amendment A1 (b), #18787).
        let view_plan = self.static_view_plan(code, data.name);
        if let Some(plan) = view_plan {
            for &(sym, slot) in &plan.static_view_slots {
                let slot = slot as usize;
                if code
                    .locals
                    .get(slot)
                    .is_none_or(|n| !sym.with_str(|s| s == n))
                {
                    continue;
                }
                if let Some(cell) = self.box_static_view_local(code, slot, sym) {
                    cells.push((sym, cell));
                }
            }
        }
        for sym in cf
            .code
            .free_var_syms
            .iter()
            .chain(cf.code.free_var_writes.iter())
        {
            if cells.iter().any(|(s, _)| s == sym) {
                continue;
            }
            // The static view bound every local of `code` the sub can see,
            // from its scope's own slot; nothing is guessed by name here.
            if view_plan.is_some() {
                break;
            }
            let name = sym.resolve();
            if !crate::env::is_plain_user_lexical(&name) {
                continue;
            }
            // The declaration the sub's own scope sees, as the compiler
            // resolved it there; a name declared below the sub is looked for
            // in this code, the innermost declaration first.
            let Some(slot) = self
                .declared_free_var_slot(code, &val, data.name, *sym)
                .or_else(|| code.locals.iter().rposition(|n| *n == name))
            else {
                // A variable of a scope around `code` is the one the running
                // closure captured, an anonymous `sub` among them.
                if code.free_var_syms.contains(sym)
                    && (!code.is_routine
                        || self.in_anonymous_routine()
                        || self.env().frame_capture_holds(*sym))
                    && let Some(held) = self.env().get_sym(*sym)
                {
                    cells.push((*sym, held.clone()));
                }
                continue;
            };
            if let Some(cell) = self.box_local_for_lexsub_capture(code, slot, &name) {
                cells.push((*sym, cell));
            }
        }
        // An `EVAL` in the sub can name any variable around its declaration.
        if cf.code.static_name_lookup && view_plan.is_none() {
            // Declarations of the name that mean different variables are told
            // apart nowhere here: those are left to the look-up by name.
            let differs = |a: &crate::opcode::LexSubFreeAlias| {
                code.sub_decl_plans_named(data.name).any(|plan| {
                    let mut aliases = plan.lexsub_free_aliases.iter();
                    aliases.any(|other| other.var == a.var && other.var_slot != a.var_slot)
                })
            };
            let plans = code.sub_decl_plans_named(data.name);
            for a in plans.flat_map(|plan| &plan.lexsub_free_aliases) {
                let Some(slot) = a.var_slot.map(|slot| slot as usize) else {
                    continue;
                };
                let name = a.var.as_str();
                if cells.iter().any(|(s, _)| *s == a.var)
                    || name.starts_with('&')
                    || code.locals.get(slot).is_none_or(|local| local != name)
                    || differs(a)
                {
                    continue;
                }
                if let Some(cell) = self.box_local_for_lexsub_capture(code, slot, name) {
                    cells.push((a.var, cell));
                }
            }
        }
        let mut siblings: Vec<(Symbol, Value)> = Vec::new();
        let own_entry = building.len();
        building.push(LexsubCapture {
            name: data.name,
            value: None,
        });
        for plan in &code.sub_decl_plans {
            let name = plan.name;
            // The routine's own name is bound too, when its body names it (a
            // recursive call): the back-edge cell below receives this very
            // capture, so the recursion stays in this activation instead of
            // reaching the registry's latest activation of the routine
            // (#18248 shape C).
            if siblings.iter().any(|(s, _)| *s == name)
                || cf.code.lexsub_origin(name) == LexsubOrigin::Outer
                || !code_may_name_routine(&cf.code, name)
            {
                continue;
            }
            // The capture made already, or for a back edge of a sibling cycle
            // the cell the routine's capture is stored into once built.
            if let Some(entry) = building.iter_mut().find(|entry| entry.name == name) {
                let value = entry
                    .value
                    .get_or_insert_with(|| Value::NIL.into_container_ref());
                siblings.push((name, value.clone()));
                continue;
            }
            // Its declaration may still wait to be registered (ADR-21203).
            self.materialize_pending_base(name);
            let of_multi = cf.code.lexsub_origin(name) == LexsubOrigin::Multi;
            let mut sibling = match of_multi {
                true => self.resolve_declared_family(name.as_str()),
                false => self.resolve_code_var_unshadowed(name.as_str()),
            };
            // An open `use` between here and the declaration may bind the name
            // (`EVAL 'outside()'` in a block that imports what `outside`
            // calls); the sub was written outside that block.
            if !of_multi
                && let Some(own) = self.activation_routine_value(plan)
                && !runs_same_routine(&own, &sibling)
            {
                sibling = own;
            }
            if !matches!(sibling.view(), ValueView::Sub(_)) {
                continue;
            }
            // A sibling declared at the program scope is the same routine in
            // every activation, and the registry keeps it for the whole run:
            // a by-name call already reaches it. Binding it would only send
            // every such call through the code-variable path (#19928).
            if routine_is_program_scoped(&sibling) {
                continue;
            }
            let sibling = self.capture_lexsub_activation_in(code, sibling, building);
            siblings.push((name, sibling));
        }
        // A `my regex` of the declaring code that the sub names or calls.
        for plan in code.token_decl_plans.iter().filter(|plan| plan.is_my) {
            let name = plan.name;
            if !siblings.iter().any(|(s, _)| *s == name)
                && cf.code.lexsub_refs.contains(&name)
                && let Some(binding) = self.declared_lexsub_binding(code, name, LexsubOrigin::Own)
            {
                siblings.push((name, binding));
            }
        }
        // The routines of the scopes around `code` it holds as bindings (an
        // `EVAL`'s unit, a closure).
        for &name in &code.lexsub_refs {
            if !siblings.iter().any(|(s, _)| *s == name)
                && code_may_name_routine(&cf.code, name)
                && let Some(binding) = self.enclosing_lexsub_binding(code, name)
            {
                siblings.push((name, binding));
            }
        }
        // The rules of `code` that the sub's regex literals call.
        for name in code.lexical_rule_names() {
            if cf.code.regex_calls_lexsub(name)
                && !siblings.iter().any(|(s, _)| *s == name)
                && let Some(rule) = self.declared_lexsub_binding(code, name, LexsubOrigin::Own)
            {
                siblings.push((name, rule));
            }
        }
        let back_edge = building[own_entry].value.take();
        // A routine that reads nothing of this activation is the same routine
        // in every activation: its self-reference resolves by name as before.
        // (A call that takes its routines out of the registry leaves no name,
        // and neither does the end of a block or an `EVAL`.)
        if cells.is_empty()
            && !cf.code.declared_in_block
            && code.inner_routine_escape != crate::opcode::InnerRoutineEscape::Bound
            && siblings.iter().all(|(s, _)| *s == data.name)
        {
            siblings.clear();
        }
        // The activation's `state` scope goes with the routine.
        let state_scope = (!cf.code.state_locals.is_empty() || cf.code.has_once)
            .then(|| {
                crate::runtime::runtime_var_meta::callable_id_key_for_syms(data.package, data.name)
            })
            .and_then(|key| Some((key, self.registration_callable_id(key)?)));
        if cells.is_empty() && siblings.is_empty() && state_scope.is_none() {
            if let Some(cell) = back_edge {
                cell.assign_into_container(val.clone());
            }
            building[own_entry].finish(&val);
            return val;
        }
        // The code object is almost always one this activation just built, so
        // its data is rewritten in place; a shared one is copied first
        // (`make_mut`).
        drop(val);
        let binds_activation = !cells.is_empty() || !siblings.is_empty();
        let new_data = data.make_mut();
        for (sym, cell) in cells {
            new_data.env.insert_sym(sym, cell);
        }
        for (name, sibling) in siblings {
            new_data.env.insert(format!("&{name}"), sibling);
        }
        if let Some((key, id)) = state_scope {
            new_data.env.insert_sym(key, Value::int(id));
        }
        if !binds_activation {
            // Nothing of the activation but its `state` scope is held.
            return Value::sub_value(data);
        }
        new_data.env.mark_activation_capture();
        // The routine closes over the declaring method's `self` and `?CLASS`
        // (ADR-14843).
        if new_data.fixtures.is_none() {
            new_data.fixtures = self.capture_fixtures();
        }
        let captured = Value::sub_value(data);
        if let Some(cell) = back_edge {
            cell.assign_into_container(captured.clone());
        }
        building[own_entry].finish(&captured);
        captured
    }

    /// Whether the running package declares the package variable `name` below
    /// the declaration of the sub whose free variables stand in `slots`: that
    /// is the variable the sub means, whichever one around the package the
    /// name shows here (`our $c = 1; { package P { our sub f { $c }; constant
    /// $c = 2 } }`).
    // Cost: O(o), o = `our` slots of `code`.
    pub(super) fn package_declares_later(
        &self,
        code: &CompiledCode,
        slots: &[(Symbol, u32)],
        name: &str,
    ) -> bool {
        let shown = slots.iter().find(|(sym, _)| sym.as_str() == name);
        let own = crate::vm::vm_env_helpers::package_qualified_candidate(
            Symbol::intern(name),
            self.current_package_sym(),
        );
        code.our_locals.iter().any(|(slot, key)| {
            shown.is_none_or(|(_, shown)| *shown as usize != *slot)
                && code.locals.get(*slot).is_some_and(|local| local == name)
                && self.locals.get(*slot).is_none_or(Value::is_nil)
                && own.is_some_and(|own| own.as_str() == key)
        })
    }

    /// A cell with the value of the `constant` in `slot`: its storage is the
    /// package's, and the capture says that the name is read-only, which the
    /// registry's mark, of whichever `$c` the calling frame binds, does not.
    /// `None` for an `our` variable that is no constant.
    // Cost: O(1).
    pub(super) fn constant_slot_cell(&self, slot: usize, name: &str) -> Option<Value> {
        let kind = self.lexicals.readonly_kind(name).filter(|kind| {
            use crate::ast::ReadonlyKind::{Immutable, ImmutableValue};
            matches!(kind, Immutable | ImmutableValue)
        })?;
        let held = self.locals.get(slot)?.clone().into_deref();
        let constant = held.into_container_ref();
        if let ValueView::ContainerRef(cell) = constant.view() {
            cell.set_binding_decision(Some(kind));
        }
        Some(constant)
    }

    /// The shared cell behind local `slot` (`name`) of the running frame,
    /// boxing the local in place when it holds a plain value. `None` for a
    /// local whose storage is elsewhere (`state`, `our`), one not yet
    /// initialized (a parameter is, also to Nil).
    fn box_local_for_lexsub_capture(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        name: &str,
    ) -> Option<Value> {
        if code.state_locals.iter().any(|(s, _)| *s == slot) {
            return None;
        }
        if code.our_locals.iter().any(|(s, _)| *s == slot) {
            return self.constant_slot_cell(slot, name);
        }
        let cur = self.locals.get(slot)?.clone();
        // A loop parameter or a nested block's variable of the name may be
        // what it means where the capture is taken: the env's binding and the
        // registry's mark are then that variable's.
        let shadowed = self.slot_is_shadowed_in_env(code, slot, &cur);
        if cur.is_container_ref() {
            if !shadowed {
                self.decide_captured_local_writable(&cur, name);
            }
            return Some(cur);
        }
        if cur.is_nil() && !code.param_locals.contains(&code.locals_sym[slot]) {
            return None;
        }
        let boxed = self.cell_of_captured_local(Some(code), slot, name, cur.into_container_ref());
        if name.starts_with('&') {
            self.register_container_cell_constraint_for_name(&boxed, name);
        }
        self.locals[slot] = boxed.clone();
        if shadowed {
            // A plain `my` is writable; a parameter's mark cannot be told here.
            if let ValueView::ContainerRef(cell) = boxed.view()
                && !code.param_locals.contains(&code.locals_sym[slot])
            {
                cell.set_binding_decision(None);
            }
        } else {
            self.decide_captured_local_writable(&boxed, name);
            self.env_mut().insert(name.to_string(), boxed.clone());
        }
        Some(boxed)
    }

    /// Give `code`'s own `my` variable `sym` in `slot` a binding cell, for a
    /// sub that rebinds it. The container in it carries the declared type, as
    /// a write through it does not go by the name.
    // Cost: O(d), d = env depth, and O(s), s = the slots of the name.
    pub(super) fn seat_rebound_slot(&mut self, code: &CompiledCode, slot: usize, sym: Symbol) {
        let Some(cur) = self.locals.get(slot).cloned() else {
            return;
        };
        if cur.is_nil()
            || !code.my_declared_sym.contains(&sym)
            || code.locals_sym.get(slot) != Some(&sym)
            || !sym.with_str(crate::env::is_user_variable_key)
            || Self::binding_cell_of(&cur).is_some()
        {
            return;
        }
        let shadowed = self.slot_is_shadowed_in_env(code, slot, &cur);
        let container = if cur.is_container_ref() {
            cur
        } else {
            let name = sym.resolve();
            let boxed =
                self.cell_of_captured_local(Some(code), slot, &name, cur.into_container_ref());
            if !name.starts_with(['@', '%', '&'])
                && let Some(declared) = self.held_slot_scalar_type(code, slot, &name)
                && declared != "Mu"
                && let ValueView::ContainerRef(cell) = boxed.view()
            {
                crate::value::register_container_constraint_named(&cell, &declared, &name);
            }
            boxed
        };
        let binding = crate::vm::vm_register_ops::wrap_in_binding_cell(container);
        self.locals[slot] = binding.clone();
        if !shadowed {
            self.env_mut().insert_sym(sym, binding);
        }
    }

    /// Give the variables around a type that `code` binds again a binding cell
    /// before its body runs: a method of a type nested in it, or the default of
    /// an attribute, can be what binds one. `own` are the body's variables.
    // Cost: O(1) for a frame that binds no variable again; else O(s * r), s =
    // `around`, r = the slots the frame binds again.
    pub(super) fn seat_slots_types_rebind(
        &mut self,
        code: &CompiledCode,
        around: &[(Symbol, u32)],
        own: &[Symbol],
    ) {
        if code.rebound_slots.is_empty() {
            return;
        }
        for (sym, slot) in around {
            if code.rebound_slots.contains(slot) && !own.contains(sym) {
                self.seat_rebound_slot(code, *slot as usize, *sym);
            }
        }
    }

    /// Whether the env binds the name of `code`'s local `slot`, which holds
    /// `cur`, to another of `code`'s locals of that name now.
    // Cost: O(1) for a name with one slot; else O(s + d), s = its slots, d = env
    // depth.
    fn slot_is_shadowed_in_env(&self, code: &CompiledCode, slot: usize, cur: &Value) -> bool {
        let Some(&sym) = code.locals_sym.get(slot) else {
            return false;
        };
        let slots = code.local_slots_of(sym);
        slots.len() > 1
            && self.env().get_sym(sym).is_some_and(|bound| {
                !bound.same_binding(cur)
                    && slots.iter().any(|&other| {
                        other as usize != slot
                            && self
                                .locals
                                .get(other as usize)
                                .is_some_and(|v| v.same_binding(bound))
                    })
            })
    }

    /// Record on the cell of a captured local whether the variable is
    /// writable: not when its name is marked read-only where the capture is
    /// taken (a parameter, a pointy alias, a constant). The captured routine's
    /// writes then ask the cell: the name-keyed registry holds the mark of a
    /// same-named variable of whichever frame calls it (ADR-11142 §2.3).
    // Cost: O(1).
    pub(super) fn decide_captured_local_writable(&self, boxed: &Value, name: &str) {
        if let ValueView::ContainerRef(cell) = boxed.view()
            && cell.binding_decision().is_none()
        {
            let kind = self.lexicals.readonly_kind(name);
            // The env may say why a sigilless term is read-only instead.
            if kind.is_some()
                || !crate::env::sigilless_readonly_key_possible_for(Symbol::intern(name))
            {
                cell.set_binding_decision(kind);
            }
        }
    }

    /// [`Self::box_local_for_lexsub_capture`] for a static view's slot, which
    /// a nested block may shadow where the capture is taken: the env's
    /// binding of the name is replaced by the cell only while it is this
    /// slot's own.
    // Cost: O(d), d = env tiers probed for the name.
    fn box_static_view_local(
        &mut self,
        code: &CompiledCode,
        slot: usize,
        sym: Symbol,
    ) -> Option<Value> {
        if code.state_locals.iter().any(|(s, _)| *s == slot)
            || code.our_locals.iter().any(|(s, _)| *s == slot)
        {
            return None;
        }
        let cur = self.locals.get(slot)?.clone();
        let visible = self
            .env()
            .get_sym(sym)
            .is_some_and(|v| v.same_binding(&cur));
        if cur.is_container_ref() {
            if visible {
                sym.with_str(|name| self.decide_captured_local_writable(&cur, name));
            }
            return Some(cur);
        }
        if cur.is_nil() && !code.param_locals.contains(&sym) {
            return None;
        }
        let boxed = cur.into_container_ref();
        let boxed = sym.with_str(|name| self.cell_of_captured_local(Some(code), slot, name, boxed));
        self.locals[slot] = boxed.clone();
        if visible {
            sym.with_str(|name| self.decide_captured_local_writable(&boxed, name));
            self.env_mut().insert_sym(sym, boxed.clone());
        }
        Some(boxed)
    }

    /// The activation capture and compiled routine of `target` when it is a
    /// block-declared routine's code object (`capture_lexsub_activation`)
    /// that a `CallOnCodeVar` may run on the named-call path
    /// (`call_compiled_function_named_in`) instead of the closure entry: a
    /// plain compiled routine, not wrapped, not a multi dispatcher or an
    /// `.assuming` carrier, and not called for its container (#13049).
    /// `names_routine`: the call names a declared sub the compiler resolved
    /// (`CompiledCode::lexsub_refs`). One that captured nothing of its
    /// activation runs there too, as the by-name call it stands for does.
    // Cost: O(1), a few field reads and one hashed probe of the wrap table.
    pub(super) fn activation_routine_of(
        &self,
        target: &Value,
        names_routine: bool,
    ) -> Option<(
        crate::gc::Gc<crate::value::SubData>,
        Arc<crate::opcode::CompiledFunction>,
    )> {
        let ValueView::Sub(data) = target.view() else {
            return None;
        };
        let cf = data.compiled_routine.as_ref()?;
        if !(data.env.is_activation_capture() || names_routine)
            || self.in_lvalue_assignment
            || data.is_decl_expr_thunk
            || !data.assumed_positional.is_empty()
            || !data.assumed_named.is_empty()
            || data
                .compiled_code
                .as_ref()
                .is_some_and(|cc| !Arc::ptr_eq(cc, &cf.code))
            || data
                .env
                .contains_key_sym(crate::symbol::well_known::multi_dispatch_candidates())
            || self.has_wrap_chain(&data)
            || Self::sub_multi_method_dispatcher_name(&data).is_some()
        {
            return None;
        }
        Some((data.clone(), Arc::clone(cf)))
    }
}

/// Whether two routine code objects run the same compiled body.
// Cost: O(1).
fn runs_same_routine(a: &Value, b: &Value) -> bool {
    match (a.view(), b.view()) {
        (ValueView::Sub(a), ValueView::Sub(b)) => {
            match (&a.compiled_routine, &b.compiled_routine) {
                (Some(a), Some(b)) => Arc::ptr_eq(&a.code, &b.code),
                (None, None) => true,
                _ => false,
            }
        }
        _ => false,
    }
}

/// Whether `routine` is a code object of a routine declared at the
/// program scope: its lexical outer is the unit, not a block or another
/// routine.
// Cost: O(1).
fn routine_is_program_scoped(routine: &Value) -> bool {
    matches!(routine.view(), ValueView::Sub(data)
    if data.compiled_routine.as_ref().is_some_and(|cf| {
        cf.code.outer_is_unit && !cf.code.declared_in_block
    }))
}

/// Whether `code` (a routine body) names the routine `name` as a call
/// target: its constant pool, or that of a closure nested in it, holds the
/// name every by-name call op reads, or it runs an `EVAL`, whose text can.
// Cost: O(k), k = the constants of `code` and of its nested closures.
fn code_may_name_routine(code: &CompiledCode, name: Symbol) -> bool {
    name.with_str(|n| {
        code.constants
            .iter()
            .any(|c| matches!(c.view(), ValueView::Str(s) if s.as_str() == n))
    }) || !code.eval_scopes.is_empty()
        || code
            .closure_compiled_codes
            .iter()
            .any(|cc| code_may_name_routine(cc, name))
}

/// Whether `value` is what a `&name` of a routine or a rule holds.
// Cost: O(1).
fn is_routine_binding(value: &Value) -> bool {
    matches!(
        value.view(),
        ValueView::Sub(_) | ValueView::Routine { .. } | ValueView::Mixin(..) | ValueView::Regex(_)
    )
}
