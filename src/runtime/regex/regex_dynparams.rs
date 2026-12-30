//! Dynamically-scoped (`$*`/`@*`/`%*`) parameters of a `token`/`rule`/`regex`.
//!
//! Raku lets a rule parameterize the subrules it calls through the dynamic
//! scope rather than through arguments:
//!
//! ```raku
//! token value($*STOPPER = '"') { \" [ \" | <char>+ \" ] }
//! token char { <?{ $*STOPPER eq '"' }> <!["]> . }
//! ```
//!
//! `value` binds `$*STOPPER` for the duration of *its* match, and everything
//! reached from its body — its own code blocks and interpolations, a subrule it
//! calls, a subrule that subrule calls — resolves `$*STOPPER` to that binding
//! until `value` returns. The same mechanism binds a start rule's `$*` params
//! from `.parse(..., :args(...))`.
//!
//! mutsu resolves a `$*` variable through the interpreter env (the key is the
//! parameter's own name: `$*S` → `"*S"`, `@*A` → `"@*A"`), so establishing the
//! binding is a matter of writing it into `self.env` around the subrule's
//! resolution *and* match — resolution too, because the rule's own pattern may
//! interpolate the variable (`rule added-words { $*word $*extra }`) — and
//! restoring the previous binding afterwards so nesting tears down correctly.
//!
//! An embedded `{ … }` block that reads such a parameter runs inline, where the
//! cursor reaches it and while the binding is still in `self.env`, so nothing
//! has to travel with the block.
//!
//! Before this, a `$*` parameter was only ever bound inside the throwaway
//! scratch interpreter that turns a rule body into a pattern string, and then
//! textually baked into *that rule's own* code blocks; nothing reached the
//! dynamic scope, so a subrule saw `Nil` and a `.parse(:args(...))` whose start
//! rule declared `$*` parameters failed outright.

use crate::value::HostValueExt;
use crate::value::StmtConstantExt;
use crate::value::ExprConstantExt;
use std::cell::RefCell;
use std::sync::atomic::{AtomicBool, Ordering};

use super::super::*;
use crate::ast::ParamDef;
use crate::env::is_dynamic_var_name;
use super::regex_rule_nameds::{accepted_args, is_slurpy_hash, slurpy_hash_binding};

/// Set the first time a `token`/`rule`/`regex` carrying a dynamically-scoped
/// parameter or a slurpy hash is registered. Almost no program has one, and every subrule
/// reference would otherwise pay a memo probe, so this gates the whole
/// mechanism behind a relaxed atomic load.
pub(crate) static ANY_DYNAMIC_TOKEN_PARAM: AtomicBool = AtomicBool::new(false);

/// One dynamically-scoped parameter of a rule: its index among the rule's
/// positional parameters, and the parameter itself (whose `name` is the env key
/// and whose `default` supplies the value when no argument is passed).
type DynParam = (usize, ParamDef);

/// The env keys a rule's dynamic parameters bound, with whatever they shadowed.
pub(crate) type SavedDynParams = Vec<(String, Option<Value>)>;

/// Cache slot: the `TOKEN_DEFS_GEN` the entry was built under + the parameters.
type CachedDynParams = (u64, Arc<Vec<DynParam>>);

thread_local! {
    /// (pkg, rule name) → its dynamic parameters, under the `TOKEN_DEFS_GEN`
    /// the entry was built for (same invalidation discipline as the parsed
    /// candidate caches next door). Resolving the defs walks the registry, so
    /// this keeps a parameterized grammar from re-deriving the signature at
    /// every match position.
    static TOKEN_DYNAMIC_PARAMS: RefCell<
        rustc_hash::FxHashMap<(String, String), CachedDynParams>,
    > = RefCell::new(rustc_hash::FxHashMap::default());
}

/// Note a freshly registered rule's signature, arming [`ANY_DYNAMIC_TOKEN_PARAM`]
/// when it declares a dynamically-scoped parameter.
pub(crate) fn note_token_def_params(param_defs: &[ParamDef]) {
    super::regex_rule_params::note_token_def_positional_params(param_defs);
    super::regex_param_defaults::note_computed_defaults(param_defs);
    if param_defs
        .iter()
        .any(|pd| {
            !pd.named && !pd.slurpy && is_dynamic_var_name(&pd.name)
                || is_slurpy_hash(pd)
                || is_term_param(pd)
        })
    {
        ANY_DYNAMIC_TOKEN_PARAM.store(true, Ordering::Relaxed);
    }
    for pd in param_defs.iter().filter(|pd| is_term_param(pd)) {
        super::regex_terms::note_term(&pd.name);
    }
    if param_defs.iter().any(is_defaulted_lexical_param) {
        ANY_DEFAULTED_TOKEN_PARAM.store(true, Ordering::Relaxed);
    }
}

/// Whether `pd` declares a term for the rule's code (`\x`, `+x`, `|c`).
// Cost: O(1).
pub(super) fn is_term_param(pd: &ParamDef) -> bool {
    pd.sigilless && !pd.name.is_empty()
}

/// Set the first time a rule whose declaration mentions `&?ROUTINE` is
/// registered. A rule's code block or call argument reads the rule it runs in,
/// which only exists as a routine frame, so every call pushes one while this is
/// armed (`rx_call_rule_frame`); other programs skip the push (it was measured
/// at ~5% of `bench-grammar-parse-big`).
pub(crate) static ANY_RULE_READS_ROUTINE: AtomicBool = AtomicBool::new(false);

/// Note a freshly registered rule's body, arming [`ANY_RULE_READS_ROUTINE`]
/// when its declaration text mentions `&?ROUTINE`.
// Cost: O(s), s = the declaration text length, until the flag is armed.
pub(crate) fn note_token_def_routine_reads(body: &[crate::ast::Stmt]) {
    if ANY_RULE_READS_ROUTINE.load(Ordering::Relaxed) {
        return;
    }
    let reads = body.iter().any(|stmt| match stmt {
        stmt if let Some(v) = stmt.expr_or_return_constant() => {
            v.regex_declared_source()
                .is_some_and(|text| text.contains("&?ROUTINE"))
                || match v.view() {
                    crate::value::ValueView::Regex(p) => p.contains("&?ROUTINE"),
                    _ => false,
                }
        }
        _ => false,
    });
    if reads {
        ANY_RULE_READS_ROUTINE.store(true, Ordering::Relaxed);
    }
}

/// Resolve `&?ROUTINE` in a rule's pattern to the rule itself, at declaration
/// time as Rakudo does: the engine pushes no routine frame per rule call, so
/// a code block or call argument could otherwise only see the routine the
/// parse was entered through (#13246). A proto candidate `b:sym<t>` is the
/// candidate, not the proto.
// Cost: O(s), s = the pattern length (a substring probe when it has none).
pub(crate) fn resolve_rule_routine_reads(body: &mut [crate::ast::Stmt], package: &str, name: &str) {
    use crate::ast::{Expr, Stmt};
    const NEEDLE: &str = "&?ROUTINE";
    if crate::qualified::is_global_package(Symbol::intern(package)) {
        return;
    }
    let lookup = format!(
        "({package}.^lookup(\"{}\"))",
        name.replace('\\', "\\\\").replace('"', "\\\"")
    );
    for stmt in body.iter_mut() {
        let (Stmt::Expr(e) | Stmt::Return(e)) = stmt else {
            continue;
        };
        let Some(v) = e.constant_value() else {
            continue;
        };
        let rewritten = match v.view() {
            crate::value::ValueView::Regex(p) if p.contains(NEEDLE) => Value::regex_closure(
                Arc::new(p.replace(NEEDLE, &lookup)),
                v.regex_closure_scope(),
                v.regex_signature(),
                None,
                v.regex_captured_topic(),
                v.regex_declared_source_arc(),
            ),
            crate::value::ValueView::RegexWithAdverbs(a) if a.pattern.contains(NEEDLE) => {
                let mut adv = a.clone();
                adv.pattern = Arc::new(a.pattern.replace(NEEDLE, &lookup));
                Value::regex_with_adverbs(adv)
            }
            _ => continue,
        };
        *e = Expr::Host(crate::ast::HostValue::new(rewritten));
    }
}

/// Set the first time a rule with a defaulted, lexically-scoped parameter
/// (`token t(Int $n = 0)` or `token t(:$n = 0)`) is registered; gates the probe in
/// [`token_defs_need_binding`] the way [`ANY_DYNAMIC_TOKEN_PARAM`] gates the
/// dynamic-parameter install.
pub(crate) static ANY_DEFAULTED_TOKEN_PARAM: AtomicBool = AtomicBool::new(false);

fn is_defaulted_lexical_param(pd: &ParamDef) -> bool {
    !pd.slurpy && pd.default.is_some() && !is_dynamic_var_name(&pd.name)
}

/// Whether a rule called with no arguments still has parameters to bind: a
/// defaulted positional or named parameter (`<sub-test>` against `token
/// sub-test(Int $indent = 0)` or `token sub-test(:$indent = 0)`) must be bound
/// to its default before the body is evaluated, so the argument-less static
/// resolver, which never binds, cannot serve it.
// Cost: O(c * p), c = candidates, p = parameters per candidate.
pub(crate) fn token_defs_need_binding(defs: &[Arc<crate::ast::FunctionDef>]) -> bool {
    defs.iter()
        .any(|def| def.param_defs.iter().any(is_defaulted_lexical_param))
}

/// Whether a value bound to a `token`/`rule`/`regex` parameter is *opaque*:
/// its `.raku` text, re-evaluated inside the rule's code blocks, would not
/// yield the same value. A closure's `.raku` is not the closure, and an
/// object's `.raku` re-parsed is at best a fresh object without the caller's
/// state (a grammar that consults a resource object in `<?{ … }>` saw an
/// empty one, DSL::Shared's `entity-name`). A container holding such a value
/// inherits it. Plain data — numbers, strings, type objects, and containers
/// of those — round-trips through its literal form and stay baked.
// Cost: O(n), n = elements reachable through nested containers of the value.
/// Does any argument (or a named argument's value) need binding for the
/// callee's match window, because baking cannot carry it into the callee's
/// code blocks ([`regex_param_value_is_opaque`]), or because it is a direct
/// Array argument that may bind an `@` parameter read by the regex body?
// Cost: O(a), a = the arguments.
pub(crate) fn regex_args_need_window(arg_values: &[Value]) -> bool {
    arg_values.iter().any(|value| match value.view() {
        ValueView::Pair(_, value) | ValueView::ValuePair(_, value) => {
            regex_param_value_is_opaque(value) || is_array_argument(value)
        }
        _ => regex_param_value_is_opaque(value) || is_array_argument(value),
    })
}

// Cost: O(1).
fn is_array_argument(value: &Value) -> bool {
    matches!(
        value.unwrap_varref().descalarize().view(),
        ValueView::Array(..)
    )
}

// Cost: O(1).
fn array_param_needs_window(param: &str, value: &Value) -> bool {
    param.starts_with('@') && is_array_argument(value)
}

pub(crate) fn regex_param_value_is_opaque(value: &Value) -> bool {
    match value.view() {
        ValueView::Sub(_)
        | ValueView::WeakSub(_)
        | ValueView::Routine { .. }
        | ValueView::Instance { .. }
        | ValueView::Mixin(..)
        | ValueView::CustomTypeInstance(_)
        | ValueView::Proxy { .. }
        | ValueView::Promise(_)
        | ValueView::Channel(_) => true,
        // A Regex closes over its defining scope, which its `.raku` text does
        // not carry; and a rule that matches it (`<$x>`, `<name=$x>`) resolves
        // the variable while it runs, so the binding has to be in the env.
        ValueView::Regex(_) | ValueView::RegexWithAdverbs(_) => true,
        // Look through a container to what it holds: a variable a closure
        // captures (`sub f { ($o, 1) }`) is read as its shared cell, and the
        // cell's `.raku` is not the object's.
        ValueView::Scalar(inner) | ValueView::VarRef { value: inner, .. } => {
            regex_param_value_is_opaque(inner)
        }
        ValueView::ContainerRef(cell) | ValueView::ContainerView(cell) => {
            let inner = cell.load();
            regex_param_value_is_opaque(&inner)
        }
        ValueView::Capture { positional, named } => {
            positional.iter().any(regex_param_value_is_opaque)
                || named.values().any(regex_param_value_is_opaque)
        }
        ValueView::Pair(_, inner) => regex_param_value_is_opaque(inner),
        ValueView::ValuePair(key, inner) => {
            regex_param_value_is_opaque(key) || regex_param_value_is_opaque(inner)
        }
        ValueView::Array(items, _) => items.iter().any(regex_param_value_is_opaque),
        ValueView::Slip(items) => items.iter().any(regex_param_value_is_opaque),
        ValueView::Hash(map) => map.values().any(regex_param_value_is_opaque),
        _ => false,
    }
}

/// What the slurpy array parameter `*@x` of `param_defs` binds from
/// `arg_values`, keyed `@x`, when that array holds an opaque element (a Regex,
/// an object; see [`regex_param_value_is_opaque`]). Its `.raku` is not the
/// value, so the rule's code blocks read the parameter at match time: the
/// match window binds this array, one array for every block, as rakudo's one
/// lexical (Regex::FuzzyToken's `<fuzzy: <a b>, /\w+/>` pops the Regex off in
/// one block and reads the rest in the next). Non-itemized lists flatten, as
/// the slurpy binds them.
// Cost: O(a), a = the elements the arguments hold.
pub(crate) fn opaque_slurpy_bindings(
    param_defs: &[ParamDef],
    arg_values: &[Value],
) -> Vec<(String, Value)> {
    fn flatten_into(value: &Value, out: &mut Vec<Value>) {
        match value.view() {
            ValueView::Array(items, _) => items.iter().for_each(|item| flatten_into(item, out)),
            ValueView::Slip(items) => items.iter().for_each(|item| flatten_into(item, out)),
            _ => out.push(value.clone()),
        }
    }
    let Some(slurpy_at) = param_defs
        .iter()
        .position(|pd| pd.slurpy && !pd.double_slurpy && !pd.named && pd.name.starts_with('@'))
    else {
        return Vec::new();
    };
    let skip = param_defs[..slurpy_at]
        .iter()
        .filter(|pd| !pd.named && !pd.is_invocant)
        .count();
    let mut items = Vec::new();
    arg_values
        .iter()
        .filter(|v| !v.unwrap_varref().is_string_pair_value())
        .skip(skip)
        .for_each(|value| flatten_into(value, &mut items));
    if !items.iter().any(regex_param_value_is_opaque) {
        return Vec::new();
    }
    vec![(param_defs[slurpy_at].name.clone(), Value::real_array(items))]
}

/// The `$*` parameters among a signature's positional parameters, or `None`.
// Cost: O(p), p = the signature's parameters.
fn collect_dynamic_params(param_defs: &[ParamDef]) -> Option<Vec<DynParam>> {
    let collected: Vec<DynParam> = param_defs
        .iter()
        .filter(|pd| !pd.named && !pd.is_invocant)
        .enumerate()
        .filter(|(_, pd)| is_dynamic_var_name(&pd.name))
        .map(|(idx, pd)| (idx, pd.clone()))
        .collect();
    (!collected.is_empty()).then_some(collected)
}

impl Interpreter {
    /// The signature of the `proto token`/`proto rule` named `name` as seen
    /// from `pkg`, following the same scope/MRO walk as
    /// [`Self::has_proto_token_in_pkg`].
    // Cost: O(s * m), s = enclosing scopes of pkg, m = MRO length.
    pub(super) fn proto_token_params_in_pkg(&self, name: &str, pkg: Symbol) -> Option<Arc<Vec<ParamDef>>> {
        if self.types.routines().proto_token_params.is_empty() {
            return None;
        }
        let name_sym = Symbol::intern(name);
        if crate::qualified::is_qualified(name_sym) {
            return self.types.routines().proto_token_params.get(name).cloned();
        }
        for scope in self.qualified_name_scopes(pkg) {
            for owner in self.types.mro_readonly(scope.as_str()) {
                let found = crate::runtime::dispatch_key::with_qualified(&owner, name, |key| {
                    self.types.routines().proto_token_params.get(key).cloned()
                });
                if found.is_some() {
                    return found;
                }
            }
        }
        crate::runtime::dispatch_key::with_qualified("GLOBAL", name, |key| {
            self.types.routines().proto_token_params.get(key).cloned()
        })
    }

    fn subrule_dynamic_params(&mut self, name: &str, pkg: Symbol) -> Arc<Vec<DynParam>> {
        let tok_gen =
            crate::runtime::regex_parse::TOKEN_DEFS_GEN.load(std::sync::atomic::Ordering::Relaxed);
        let key = (pkg.to_string(), name.to_string());
        if let Some(hit) = TOKEN_DYNAMIC_PARAMS.with(|c| {
            c.borrow()
                .get(&key)
                .filter(|(cached_gen, _)| *cached_gen == tok_gen)
                .map(|(_, v)| Arc::clone(v))
        }) {
            return hit;
        }
        // A `proto token p($*K) {*}` declares the parameters for all of its
        // candidates, so its own signature wins; otherwise a proto/multi rule
        // may spread them over several defs, and the dynamic parameters are a
        // property of the signature, so take them from the first candidate
        // that declares any.
        let params = self
            .proto_token_params_in_pkg(name, pkg)
            .and_then(|defs| collect_dynamic_params(&defs))
            .or_else(|| {
                self.resolve_token_defs_in_pkg(name, pkg)
                    .into_iter()
                    .find_map(|def| collect_dynamic_params(&def.param_defs))
            })
            .unwrap_or_default();
        let arc = Arc::new(params);
        TOKEN_DYNAMIC_PARAMS.with(|c| {
            c.borrow_mut().insert(key, (tok_gen, Arc::clone(&arc)));
        });
        arc
    }

    /// Establish the dynamically-scoped parameters of rule `name` for the
    /// duration of one invocation, taking each value from the matching
    /// positional argument or, failing that, from the parameter's default.
    /// Returns `None` (and touches nothing) when the rule declares none, which
    /// is the overwhelmingly common case.
    pub(crate) fn install_subrule_dynamic_params(
        &mut self,
        spec: &crate::runtime::regex::regex_helpers::NamedRegexLookupSpec,
        pkg: Symbol,
        arg_values: &[Value],
    ) -> Option<SavedDynParams> {
        // A `<&$re(...)>` reference to a lexical Regex brings its own defining
        // scope, which has to be live for the same window: the value's code
        // blocks run at match time in this env, and the lexicals they close
        // over exist nowhere else. Same install/restore discipline, same
        // saved-shadow list.
        let lexical = self.install_lexical_regex_closure_scope(spec, pkg);
        self.install_subrule_dynamic_params_named(&spec.lookup_name, pkg, arg_values, lexical)
    }

    /// [`Self::install_subrule_dynamic_params`] for a rule named directly
    /// rather than through a `<…>` reference — a grammar's start rule, whose
    /// `$*` parameters `.parse(:args(...))` fills in. `prior` carries bindings
    /// an earlier install in the same window made, so one restore undoes both.
    pub(crate) fn install_subrule_dynamic_params_named(
        &mut self,
        name: &str,
        pkg: Symbol,
        arg_values: &[Value],
        prior: Option<SavedDynParams>,
    ) -> Option<SavedDynParams> {
        // The rule's runtime parameters (`regex_rule_params`) are bound first:
        // its `"..."` atoms' qq thunks may read them.
        let prior = if arg_values.is_empty() {
            prior
        } else {
            self.install_runtime_rule_params(
                name,
                Symbol::intern(name),
                pkg,
                arg_values,
                prior,
            )
        };
        // The rule's `"..."` atoms' qq thunks run in the same window, so the
        // pre-pass sees their results while the rule's pattern is parsed.
        let prior = self.install_subrule_qq_thunks(name, pkg, prior);
        let needs_value_window = regex_args_need_window(arg_values);
        if !ANY_DYNAMIC_TOKEN_PARAM.load(Ordering::Relaxed) && !needs_value_window {
            return prior;
        }
        let mut saved = prior.unwrap_or_default();
        if ANY_DYNAMIC_TOKEN_PARAM.load(Ordering::Relaxed) {
            for def in self.resolve_token_defs_in_pkg(name, pkg) {
                if let Some((key, value)) = slurpy_hash_binding(&def.param_defs, arg_values) {
                    saved.push((key.clone(), self.env.get(&key).cloned()));
                    self.env.insert(key, value);
                }
            }
            self.install_term_params(name, pkg, arg_values, &mut saved);
        }
        // An opaque argument (a closure, an object — see
        // [`regex_param_value_is_opaque`]) must stay *that* value when the
        // callee's code blocks run. A direct Array argument to an `@`
        // parameter must also stay bound so the regex body can interpolate
        // its elements as alternatives. The scratch interpreter that builds
        // the pattern has the binding, but matching runs in this interpreter;
        // keep the needed values in its resolve-and-match window.
        if needs_value_window {
            let positional: Vec<&Value> = arg_values
                .iter()
                .filter(|v| !v.unwrap_varref().is_string_pair_value())
                .collect();
            for def in self.resolve_token_defs_in_pkg(name, pkg) {
                for (key, value) in opaque_slurpy_bindings(&def.param_defs, arg_values) {
                    saved.push((key.clone(), self.env.get(&key).cloned()));
                    self.env.insert(key, value);
                }
                let mut positional_idx = 0usize;
                for pd in def.param_defs.iter() {
                    if !pd.named {
                        if pd.is_invocant || pd.slurpy {
                            continue;
                        }
                        let idx = positional_idx;
                        positional_idx += 1;
                        // A `$*` parameter is bound below, for every value.
                        if is_dynamic_var_name(&pd.name) {
                            continue;
                        }
                        let Some(value) = positional.get(idx) else {
                            continue;
                        };
                        if regex_param_value_is_opaque(value)
                            || array_param_needs_window(&pd.name, value)
                        {
                            saved.push((pd.name.clone(), self.env.get(&pd.name).cloned()));
                            self.env.insert(pd.name.clone(), (*value).clone());
                        }
                        continue;
                    }
                    if pd.named_alias {
                        continue;
                    }
                    let Some(value) = arg_values.iter().rev().find_map(|arg| match arg.view() {
                        ValueView::Pair(key, value) => pd
                            .named_external_keys()
                            .iter()
                            .any(|candidate| candidate == key.as_str())
                            .then_some(value),
                        _ => None,
                    }) else {
                        continue;
                    };
                    if !regex_param_value_is_opaque(value)
                        && !array_param_needs_window(&pd.name, value)
                    {
                        continue;
                    }
                    saved.push((pd.name.clone(), self.env.get(&pd.name).cloned()));
                    self.env.insert(pd.name.clone(), value.clone());
                }
            }
        }
        let params = self.subrule_dynamic_params(name, pkg);
        if params.is_empty() {
            return (!saved.is_empty()).then_some(saved);
        }
        // Named arguments (`:args(:x(1),)`) never fill a positional slot.
        let positional: Vec<&Value> = arg_values
            .iter()
            .filter(|v| !v.unwrap_varref().is_string_pair_value())
            .collect();
        saved.reserve(params.len());
        for (idx, pd) in params.iter() {
            let value = match positional.get(*idx) {
                Some(v) => (*v).clone(),
                None => match pd.default.as_ref() {
                    Some(default) => match self.eval_param_default(pd, default) {
                        Ok(v) => v,
                        Err(_) => continue,
                    },
                    None => continue,
                },
            };
            saved.push((pd.name.clone(), self.env.get(&pd.name).cloned()));
            self.env.insert(pd.name.clone(), value);
        }
        (!saved.is_empty()).then_some(saved)
    }

    /// Bind the sigilless parameters of the rule `name`, the terms its code
    /// reads, as a routine's call binds them. The first candidate whose
    /// signature accepts the arguments decides.
    // Cost: O(c * p), c = the rule's candidates, p = their parameters, plus
    // what the binding of one with a sigilless parameter runs.
    fn install_term_params(
        &mut self,
        name: &str,
        pkg: Symbol,
        args: &[Value],
        saved: &mut SavedDynParams,
    ) {
        for def in self.resolve_token_defs_in_pkg(name, pkg) {
            if !def.param_defs.iter().any(is_term_param) {
                continue;
            }
            let env = self.env.clone();
            let accepted = accepted_args(&def.param_defs, args);
            let bound =
                self.bind_function_args_values(&def.param_defs, &def.params, &accepted);
            let bound_env = std::mem::replace(&mut self.env, env);
            if bound.is_err() {
                continue;
            }
            for pd in def.param_defs.iter().filter(|pd| is_term_param(pd)) {
                let key = Symbol::intern(&pd.storage_name());
                for key in [
                    key,
                    crate::runtime::runtime_var_meta::sigilless_readonly_key_for_sym(key),
                    crate::runtime::runtime_var_meta::sigilless_alias_key_for_sym(key),
                ] {
                    saved.push((key.resolve(), self.env.get_sym(key).cloned()));
                    match bound_env.get_sym(key).cloned() {
                        Some(value) => {
                            self.env.insert_sym(key, value);
                        }
                        None => {
                            self.env.remove_sym(key);
                        }
                    }
                }
            }
            return;
        }
    }

    /// Bind the parameters of the start rule `name` to `args`, or to their
    /// defaults, for the code of its pattern, which runs in this env. The
    /// first candidate whose signature accepts the arguments decides.
    /// `None` when no candidate declares a parameter.
    // Cost: O(c * p), c = the candidates, p = their parameters, plus the
    // defaults.
    pub(crate) fn bind_start_rule_params(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<SavedDynParams> {
        let defs = self.resolve_token_defs(name)?;
        for def in defs.iter().filter(|def| !def.param_defs.is_empty()) {
            let saved: SavedDynParams = def
                .param_defs
                .iter()
                .map(|pd| pd.storage_name().into_owned())
                .map(|key| (key.clone(), self.env.get(&key).cloned()))
                .collect();
            if self
                .bind_function_args_values(
                    &def.param_defs,
                    &def.params,
                    &accepted_args(&def.param_defs, args),
                )
                .is_ok()
            {
                return Some(saved);
            }
            self.restore_subrule_dynamic_params(saved);
        }
        None
    }

    /// Tear the bindings [`Self::install_subrule_dynamic_params`] made back down,
    /// restoring whatever they shadowed (an enclosing rule's binding of the same
    /// name, most often).
    pub(crate) fn restore_subrule_dynamic_params(&mut self, saved: SavedDynParams) {
        for (key, prior) in saved.into_iter().rev() {
            // An `is rw` runtime parameter's alias entry sits after the
            // parameter's own, so it is seen first: the final value goes back
            // to the caller's variable before the parameter is un-shadowed.
            if let Some((param, caller)) = super::regex_rule_params::split_rw_alias_key(&key) {
                if let Some(value) = self.env.get(param).cloned() {
                    if let Some(set) = self.coherence.carrier_writes.as_mut() {
                        set.insert(caller.to_string());
                    }
                    self.env.insert(caller.to_string(), value.clone());
                    self.coherence.pending_local_updates.push((caller.to_string(), value));
                }
                continue;
            }
            match prior {
                Some(value) => {
                    self.env.insert(key, value);
                }
                None => {
                    self.env.remove(&key);
                }
            }
        }
    }
}


/// Keep a rule frame's final values on the subrule's own capture node. They
/// must not remain in the caller's delta: the subrule's action needs them,
/// but its caller's action runs after the subrule frame has ended.
pub(super) fn attach_grammar_dynvars_to_named_caps(
    caps: &mut RegexCaptures,
    atom: &RegexAtom,
    values: &[(String, Value)],
) {
    let RegexAtom::Named(name) = atom else {
        return;
    };
    let spec = name.spec();
    let capture_symbols = if spec.silent {
        vec![spec.silent_marker_sym]
    } else {
        let mut symbols = Vec::with_capacity(2);
        if let Some(capture_sym) = spec.capture_sym {
            symbols.push(capture_sym);
        }
        if !spec.alias_replaces_original && !symbols.contains(&spec.lookup_sym) {
            symbols.push(spec.lookup_sym);
        }
        symbols
    };
    for capture_sym in capture_symbols {
        let Some(slot) = caps.named.get_mut(&capture_sym) else {
            continue;
        };
        for node in &mut slot.nodes {
            let node = std::sync::Arc::make_mut(node);
            let node_vars = &mut node.kids_mut().regex_vars;
            for (key, value) in values {
                node_vars
                    .entry(key.clone())
                    .or_insert_with(|| value.clone());
            }
        }
    }
}
