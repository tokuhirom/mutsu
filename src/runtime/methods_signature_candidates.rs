//! Signature/candidate introspection: named-param keys, call-arg matching,
//! candidate routine lookup, and arity/count Value builders.
use crate::value::{FunctionDefHostExt};
use crate::compiled_lazy::RoutineBodySlot;
use super::*;
use crate::symbol::Symbol;
use crate::value::signature::{
    SubSignatureKey, cache_sub_signature, cached_sub_signature, extract_sig_info,
    make_signature_value_with_owner, param_defs_to_sig_info,
};

impl Interpreter {
    /// Append Rakudo's `" (Package::Name)"` suffix to a `Code` object's
    /// `.file` answer, matching real Raku's `Code.file` for a routine
    /// declared in a real compilation unit (a `use`d/`require`d module) as
    /// opposed to the mainline script. The suffix names the *compunit's own*
    /// package identity — the `unit module`/`unit class` it declares, or (its
    /// most common form in the ecosystem, e.g. `Identity::Utils`) the name it
    /// was `use`d under when no such header exists — NOT the specific
    /// lexical package the routine itself sits in: a method on a class
    /// nested inside a module still reports the *module's* name, never the
    /// class's (`Interpreter::lexical_package_for_frame` already implements
    /// exactly this compunit-identity lookup for backtrace frames).
    ///
    /// This is not cosmetic: `Identity::Utils`'s ecosystem-wide "did this sub
    /// come from my own compunit" idiom is exactly
    /// `&code.file.ends-with("($module)")` (used to filter `UNIT::` symbol
    /// lookups down to ones declared in the current file, e.g.
    /// `Code::Coverable`'s `EXPORT`). Without the suffix every such check
    /// fails and the module silently exports nothing (ecosystem `Code::Coverage`).
    pub(super) fn format_routine_file(&self, file: String, source_file: Option<Symbol>) -> String {
        // Code compiled by an `EVAL` is its own compunit: rakudo spells its
        // file bare (`EVAL_0`, or the `:filename` given), even when the EVAL
        // runs inside a module (#21836).
        if let Some(src) = source_file
            && crate::runtime::eval_unit_parent(self.io.unit_of_source_sym(Some(src))).is_some()
        {
            return file;
        }
        match self.lexical_package_for_frame(source_file) {
            Some(package) => format!("{file} ({})", package.resolve()),
            None => file,
        }
    }



    pub(crate) fn capture_to_call_args(value: &Value) -> Vec<Value> {
        // An itemized Capture (`$c.item`, an element of an Array) is still
        // the Capture.
        match value.descalarize().view() {
            ValueView::Capture { positional, named } => {
                // A positional Pair travels as the positional (`ValuePair`)
                // flavour, as a call site's `ContainerizePair` makes it;
                // the named flavour would read back as a named argument
                // (`-> Pair $p { }.cando(\($pair))` must match).
                let mut args: Vec<Value> = positional
                    .iter()
                    .map(|item| match item.view() {
                        ValueView::Pair(k, v) => {
                            Value::value_pair(Value::str(k.clone()), v.clone())
                        }
                        _ => item.clone(),
                    })
                    .collect();
                for (k, v) in named.iter() {
                    args.push(Value::pair(k.clone(), v.clone()));
                }
                args
            }
            _ => vec![value.clone()],
        }
    }


    /// The `__mutsu_var_target` env-key name a `.VAR` reflection value (or a
    /// `Mixin`-wrapped one) carries, if any. `pub(crate)` (rather than
    /// `pub(super)`) so `vm::vm_mixin_does_ops`'s `trait_mod:<does>` writeback
    /// helper can resolve a `Variable:D` argument back to its live variable —
    /// see `__mutsu_trait_mod_does_apply`.
    pub(crate) fn var_target_from_meta_value(value: &Value) -> Option<String> {
        match value.view() {
            ValueView::Mixin(inner, _) => Self::var_target_from_meta_value(inner),
            ValueView::Instance { attributes, .. } => {
                match attributes
                    .as_map()
                    .get(crate::sym!("__mutsu_var_target"))
                    .map(Value::view)
                {
                    Some(ValueView::Str(name)) => Some(name.to_string()),
                    _ => None,
                }
            }
            _ => None,
        }
    }

    /// The candidates the core table lists for the method object of a built-in
    /// method; empty for any other method object.
    // Cost: as `builtin_routine_candidates`, O(1) for a user's method.
    pub(super) fn built_in_method_candidates(&self, method_obj: &Value) -> Vec<Value> {
        let ValueView::Instance { attributes, .. } = method_obj.view() else {
            return Vec::new();
        };
        let map = attributes.as_map();
        if !map.contains_key(super::methods_code_render::BUILT_IN_METHOD) {
            return Vec::new();
        }
        match (map.get("__mutsu_lookup_class"), map.get("__mutsu_lookup_method")) {
            (Some(class), Some(method)) => {
                self.builtin_routine_candidates(&class.to_string_value(), &method.to_string_value())
            }
            _ => Vec::new(),
        }
    }

    /// `Method.cando(\(invocant, args))` on a `.^find_method` / `.^lookup` object:
    /// the candidates (a multi dispatcher's, else the method itself) that accept
    /// the capture. The invocant (first capture element) is not part of a
    /// method's declared signature, so the rest of the capture is matched.
    // Cost: O(c * p), c = candidates, p = parameters per candidate.
    pub(super) fn method_object_cando(
        &mut self,
        method_obj: &Value,
        capture: &Value,
    ) -> Result<Value, RuntimeError> {
        let all_args = Self::capture_to_call_args(capture);
        let built_in = self.built_in_method_candidates(method_obj);
        let candidates: Vec<Value> = match method_obj.view() {
            _ if !built_in.is_empty() => built_in,
            ValueView::Instance { attributes, .. } => {
                let map = attributes.as_map();
                match map.get("candidates").cloned().and_then(Value::into_array) {
                    Some((items, _)) if !items.is_empty() => items.to_vec(),
                    _ => {
                        drop(map);
                        // A built-in method's object has no candidates
                        // attribute; its `.candidates` is answered from the
                        // core table.
                        match self
                            .call_method_with_values(method_obj.clone(), "candidates", Vec::new())
                            .ok()
                            .and_then(Value::into_array)
                        {
                            Some((items, _)) if !items.is_empty() => items.to_vec(),
                            _ => vec![method_obj.clone()],
                        }
                    }
                }
            }
            _ => vec![method_obj.clone()],
        };
        let mut matching = Vec::new();
        for candidate in candidates {
            // A built-in method's candidates are plain code objects; a user
            // method's carry theirs as the `__mutsu_method_callable` payload of
            // a Method instance. A `where` that dies fails the `cando`, as in
            // rakudo.
            let callable = match candidate.view() {
                ValueView::Instance { attributes, .. } => {
                    attributes.as_map().get(crate::sym!("__mutsu_method_callable")).cloned()
                }
                ValueView::Sub(_) => Some(candidate.clone()),
                _ => None,
            };
            if let Some(c) = callable
                && self.candidate_matches_capture(&c, &all_args)?
            {
                matching.push(candidate);
            }
        }
        Ok(Value::array(matching))
    }

    /// [`Self::candidate_matches_call_args`] for a whole call `capture`
    /// (`\(Str, $arg)`), where a method candidate's invocant is the capture's
    /// first positional: `Str.^can('Numeric')[0].candidates[0].cando(\(Str))`.
    /// The invocant is checked against the candidate's invocant parameter and
    /// the rest against its other parameters; a capture without any positional
    /// cannot supply an invocant, so it matches no method candidate.
    // Cost: O(p), p = parameters of the candidate.
    pub(super) fn candidate_matches_capture(
        &mut self,
        candidate: &Value,
        call_args: &[Value],
    ) -> Result<bool, RuntimeError> {
        self.without_match_defaults(|this| this.capture_fits_candidate(candidate, call_args))
    }

    /// [`Self::candidate_matches_capture`]'s match.
    // Cost: O(p), p = parameters of the candidate.
    fn capture_fits_candidate(
        &mut self,
        candidate: &Value,
        call_args: &[Value],
    ) -> Result<bool, RuntimeError> {
        let ValueView::Sub(data) = candidate.view() else {
            return self.candidate_matches_call_args(candidate, call_args);
        };
        // `cando` asks what a signature accepts, not whether a coercion would
        // succeed: `Int(Cool) $base` accepts any `Cool`, `"beer"` included.
        let accepted = if data.param_defs.iter().any(|p| {
            p.type_constraint
                .as_deref()
                .is_some_and(crate::runtime::types::is_coercion_constraint)
        }) {
            let mut widened = (**data).clone();
            let mut positionals = call_args.iter().filter(|arg| !matches!(arg.view(), ValueView::Pair(..)));
            let mut defs: Vec<crate::ast::ParamDef> = Vec::with_capacity(data.param_defs.len());
            for p in data.param_defs.iter() {
                let mut p = p.clone();
                let arg = if p.named { None } else { positionals.next() };
                if let Some(c) = p.type_constraint.as_deref()
                    && let Some((target, source)) = crate::runtime::types::parse_coercion_type(c)
                {
                    // A value of the target type needs no coercion:
                    // `Int(Str) $a` accepts 1 as it is.
                    let ready = source.is_some()
                        && arg.is_some_and(|arg| self.type_matches_value(target, arg));
                    let accepted = if ready { target } else { source.unwrap_or("Any") };
                    p.type_constraint = Some(accepted.to_string());
                }
                defs.push(p);
            }
            widened.param_defs = std::sync::Arc::new(defs);
            Some(Value::sub_value(crate::gc::Gc::new(widened)))
        } else {
            None
        };
        let candidate = accepted.as_ref().unwrap_or(candidate);
        let ValueView::Sub(data) = candidate.view() else {
            return self.candidate_matches_call_args(candidate, call_args);
        };
        let Some(invocant) = data.param_defs.iter().find(|p| p.is_invocant) else {
            return self.candidate_matches_call_args(candidate, call_args);
        };
        let Some((first, rest)) = call_args.split_first() else {
            return Ok(false);
        };
        Ok(self
            .args_match_param_types(std::slice::from_ref(first), std::slice::from_ref(invocant))?
            && self.candidate_matches_call_args(candidate, rest)?)
    }

    pub(super) fn candidate_matches_call_args(
        &mut self,
        candidate: &Value,
        args: &[Value],
    ) -> Result<bool, RuntimeError> {
        match candidate.view() {
            ValueView::Sub(data) => {
                if data.empty_sig && !args.is_empty() {
                    return Ok(false);
                }
                if data.param_defs.is_empty() && !data.params.is_empty() {
                    if args.iter().any(|arg| {
                        matches!(
                            arg.view(),
                            ValueView::Pair(key, _) if key != "__mutsu_test_callsite_line"
                        )
                    }) {
                        return Ok(false);
                    }
                    let positional = args
                        .iter()
                        .filter(|arg| {
                            !matches!(arg.view(), ValueView::Pair(..) | ValueView::ValuePair(..))
                        })
                        .count();
                    return Ok(positional == data.params.len());
                }
                // A block that names no parameter takes one optional topic.
                if data.param_defs.is_empty()
                    && !data.empty_sig
                    && matches!(args, [arg] if !matches!(arg.view(), ValueView::Pair(..)))
                {
                    let count =
                        self.code_arity_count(candidate, crate::runtime::ArityCount::Count);
                    return Ok(matches!(count, Some(Ok(count)) if count == Value::int(1)));
                }
                // A routine or block without an invocant matches like a sub
                // call: a positional Pair (`ValuePair`) is a positional
                // argument there, while the method matcher reads a Str-keyed
                // one as named.
                if data
                    .param_defs
                    .iter()
                    .any(|p| p.is_invocant)
                {
                    self.method_args_match(args, &data.param_defs)
                } else {
                    self.args_match_param_types(args, &data.param_defs)
                }
            }
            ValueView::WeakSub(weak) => match weak.upgrade() {
                Some(strong) => self.method_args_match(args, &strong.param_defs),
                None => Ok(false),
            },
            ValueView::Routine { name, .. } => self
                .resolve_function_with_types(name.as_str(), args)
                .map(|def| def.is_some()),
            _ => Ok(false),
        }
    }

    /// `Code.line`/`Code.file` for a code object that carries no declaration
    /// location of its own: a multi *dispatcher* (built by name, with no
    /// `CompiledFunction` behind it) or a by-name `Routine` value.
    ///
    /// Rakudo answers a dispatcher from its first candidate
    /// (`&mm.line == &mm.candidates[0].line`), which is what the registry walk
    /// below reproduces. A routine with no registered candidate at all — a core
    /// operator or builtin implemented in Rust, e.g. `&infix:<+>` — has no Raku
    /// source, so both answers are `None`/`Nil`. Rakudo prints a
    /// `SETTING::src/core.c/...` path there; mutsu has no such setting file, and
    /// synthesizing a path that looks real would be a fabrication, so the honest
    /// "unknown" is reported instead.
    pub(super) fn routine_decl_location(
        &self,
        package: &str,
        name: &str,
    ) -> (Option<u32>, Option<String>) {
        for candidate in self.routine_candidate_subs(package, name) {
            if let ValueView::Sub(data) = candidate.view()
                && (data.source_line.is_some() || data.source_file.is_some())
            {
                return (data.source_line, data.source_file.map(|file| file.resolve()));
            }
        }
        // A top-level `my token`/`my regex`/`my rule` (or one declared `our`)
        // has no entry in `routines().functions` at all — its `FunctionDef`
        // lives in `Registry::token_defs` instead (ADR-0009: no compiled
        // body). `&top-tok.line` reaches here as a by-name `Routine` value the
        // same way a bare sub reference does, so check that table too,
        // reporting the first-declared candidate's location (mirroring the
        // multi-dispatcher convention above).
        let exact_local = Symbol::intern(crate::qualified::qualified_text(package, name).as_str());
        let exact_global = Symbol::intern(&format!("GLOBAL::{name}"));
        let scoped = crate::runtime::regex::regex_held_rules::scoped_rule_key(
            Symbol::intern(package),
            name,
        );
        let registry = self.types.routines();
        if let Some(def) = scoped
            .and_then(|scoped| registry.token_defs.get(&scoped))
            .or_else(|| registry.token_defs.get(&exact_local))
            .or_else(|| registry.token_defs.get(&exact_global))
            .and_then(|defs| defs.first())
        {
            return (def.source_line.map(|l| l as u32), def.source_file.clone());
        }
        (None, None)
    }

    pub(super) fn routine_candidate_subs(&self, package: &str, name: &str) -> Vec<Value> {
        self.candidate_subs_from_defs(self.routine_candidate_defs(package, name))
    }

    /// The code objects of the candidates `defs` ([`Self::routine_candidate_defs`]).
    // Cost: O(c * e), c = candidates, e = the env each one captures.
    pub(super) fn candidate_subs_from_defs(
        &self,
        defs: Vec<(std::sync::Arc<crate::ast::FunctionDef>, bool)>,
    ) -> Vec<Value> {
        defs.into_iter()
            .enumerate()
            .map(|(multi_idx, (def, is_multi_key))| {
                if let Some(code) = def.dispatchee() {
                    return code.clone();
                }
                let mut env = self.env.clone();
                // Store the multi index for doc comment lookup
                env.insert(
                    "__mutsu_multi_index".to_string(),
                    Value::int(multi_idx as i64),
                );
                if is_multi_key {
                    env.insert("__mutsu_is_multi_candidate".to_string(), Value::TRUE);
                }
                // The candidate's return spec is its own, never the running
                // frame's: a definite one (`--> True`, `--> 5`) is what the
                // call answers, and a type is enforced, when the candidate
                // runs through its code object (an imported multi's
                // dispatcher captures these).
                env.remove_sym(crate::symbol::well_known::return_type());
                if let Some(return_type) = &def.return_type {
                    env.insert(
                        "__mutsu_return_type".to_string(),
                        Value::str(return_type.clone()),
                    );
                }
                let fingerprint =
                    crate::ast::function_body_fingerprint(&def.params, &def.param_defs, &def.body);
                let (package_sym, name_sym) = (def.package, def.name);
                let mut data = Value::sub_data_for_routine(
                    package_sym,
                    name_sym,
                    def.params.clone(),
                    def.param_defs.clone(),
                    def.body.clone(),
                    def.is_rw,
                    env,
                    def.compiled_fn().cloned(),
                    Vec::new(),
                );
                // One declaration is one object however often `.candidates`
                // is asked (`.WHERE`, `nqp::objectid`), and it keeps the roles
                // a `does` composed into it (the declaration's cell, #19955).
                data.id = stable_candidate_id(package_sym, name_sym, fingerprint);
                data.is_rebuilt = false;
                data.routine_cell = def.routine_cell().clone();
                Value::from_sub_data(data)
            })
            .collect()
    }


    pub(super) fn sub_signature_value(&self, data: &crate::value::SubData) -> Value {
        // A signature bound to the routine's `$!signature` (ADR-11827 cell).
        if let Some(bound) = data.routine_cell.bound_signature() {
            return bound;
        }
        // `.assuming(...)` clones the primed sub's `SubData` verbatim --
        // `id`, `compiled_routine`, `compiled_code` all unchanged -- and only
        // mutates `assumed_positional`/`assumed_named` on the clone (see the
        // `"assuming"` arm above). So two differently-primed wrappers of the
        // SAME declaration share every field `sub_signature_cache_key` reads,
        // and would collide on one cache entry despite having different
        // effective signatures. Bypass the cache for a primed sub entirely;
        // it is a one-off wrapper value, not something repeated `.signature`
        // reads on the same identity are expected to return a stable object
        // for.
        let is_primed = !data.assumed_positional.is_empty() || !data.assumed_named.is_empty();
        // A routine whose parameters carry code binds a capture for its
        // signature's `ACCEPTS` (`SigInfo::binder`) in its own scope. Its
        // signature is still one object per declaration, as rakudo's is --
        // a signature literal's (an empty routine's) too -- and reads the
        // scope of the closure it was last asked of (#18661, #18728).
        let captured_constraint = |name: &str| {
            crate::runtime::signature_type_canon::captured_value_constraint(&data.env, name)
                .or_else(|| data.routine_cell.value_constraint(name))
        };
        let has_value_constraint = data.param_defs.iter().any(|param| {
            param
                .type_constraint
                .as_deref()
                .and_then(captured_constraint)
                .is_some()
        });
        let binds_for_accepts = !is_primed
            && (has_value_constraint || crate::value::signature::params_carry_code(&data.param_defs));
        // The declaration's own object, when one was materialized: a trait
        // that ran on the routine edited that one (#20040).
        let per_declaration = !is_primed && !binds_for_accepts;
        if per_declaration && let Some(object) = data.routine_cell.signature_object() {
            return object;
        }
        let cache_key = (!is_primed).then(|| sub_signature_cache_key(data));
        if let Some(key) = &cache_key
            && let Some(cached) = cached_sub_signature(key)
        {
            if per_declaration {
                data.routine_cell.remember_signature_object(&cached);
            }
            if binds_for_accepts && let ValueView::Instance { id, .. } = cached.view() {
                crate::value::signature::set_sig_binder(
                    id,
                    Value::sub_value(crate::gc::Gc::new(data.clone())),
                );
            }
            return cached;
        }
        let param_defs =
            crate::runtime::methods_signature::assumed_signature_param_defs(data, &data.assumed_positional, &data.assumed_named)
                .unwrap_or_else(|| {
                    if !data.params.is_empty() {
                        crate::ast::placeholder_params(&data.params, data.is_bare_block)
                    } else {
                        let (use_positional, use_named) =
                            crate::method_signature_shared::auto_signature_uses(&data.body);
                        let mut defs = Vec::new();
                        // A *bare* block `{ ... }` has an implicit `$_` parameter
                        // (default from the outer topic). A pointy block `-> { ... }`
                        // is also a `Block` (`is_bare_block` is set for the `.WHAT`),
                        // but its signature is explicit — an empty `-> {}` takes no
                        // arguments, so it must NOT gain the implicit `$_` (which
                        // would render its signature as `($$_?)` and break
                        // `.raku`/`.gist` round-tripping).
                        let is_pointy = data
                            .compiled_code
                            .as_ref()
                            .is_some_and(|cc| cc.is_pointy_block);
                        if data.is_bare_block && !is_pointy && !use_positional {
                            defs.push(ParamDef { spans: Default::default(), trait_host: Default::default(),
                                implicit_invocant: Default::default(),
                                does_target: Default::default(),
                                elems_exposed: Default::default(),
                                elems_slipped: Default::default(),
                                target: Default::default(),
                                type_capture: None,
                                type_capture_smiley: None,
                                name: "$_".to_string(),
                                default: Some(Expr::Var("$_".to_string())),
                                multi_invocant: true,
                                required: false,
                                named: false,
                                named_alias: false,
                                slurpy: false,
                                double_slurpy: false,
                                onearg: false,
                                sigilless: false,
                                type_constraint: (data.name.as_str()
                                    == crate::value::signature_where::CONSTRAINT_BLOCK)
                                    .then(|| "Mu".to_string()),
                                literal_value: None,
                                sub_signature: None,
                                where_constraint: None,
                                traits: Vec::new(),
                                optional_marker: true,
                                outer_sub_signature: None,
                                code_signature: None,
                                is_invocant: false,
                                shape_constraints: None,
                                block_param: true,
                                code: Default::default(),
                                trait_args: Vec::new(),
                            });
                        }
                        if use_positional {
                            defs.push(ParamDef { spans: Default::default(), trait_host: Default::default(),
                                implicit_invocant: Default::default(),
                                does_target: Default::default(),
                                elems_exposed: Default::default(),
                                elems_slipped: Default::default(),
                                target: Default::default(),
                                type_capture: None,
                                type_capture_smiley: None,
                                name: "@_".to_string(),
                                default: None,
                                multi_invocant: true,
                                required: false,
                                named: false,
                                named_alias: false,
                                slurpy: true,
                                double_slurpy: false,
                                onearg: false,
                                sigilless: false,
                                type_constraint: None,
                                literal_value: None,
                                sub_signature: None,
                                where_constraint: None,
                                traits: Vec::new(),
                                optional_marker: false,
                                outer_sub_signature: None,
                                code_signature: None,
                                is_invocant: false,
                                shape_constraints: None,
                                block_param: false,
                                code: Default::default(),
                                trait_args: Vec::new(),
                            });
                        }
                        if use_named {
                            defs.push(ParamDef { spans: Default::default(), trait_host: Default::default(),
                                implicit_invocant: Default::default(),
                                does_target: Default::default(),
                                elems_exposed: Default::default(),
                                elems_slipped: Default::default(),
                                target: Default::default(),
                                type_capture: None,
                                type_capture_smiley: None,
                                name: "%_".to_string(),
                                default: None,
                                multi_invocant: true,
                                required: false,
                                named: false,
                                named_alias: false,
                                slurpy: true,
                                double_slurpy: false,
                                onearg: false,
                                sigilless: false,
                                type_constraint: None,
                                literal_value: None,
                                sub_signature: None,
                                where_constraint: None,
                                traits: Vec::new(),
                                optional_marker: false,
                                outer_sub_signature: None,
                                code_signature: None,
                                is_invocant: false,
                                shape_constraints: None,
                                block_param: false,
                                code: Default::default(),
                                trait_args: Vec::new(),
                            });
                        }
                        defs
                    }
                });
        let return_type = data
            .env
            .get("__mutsu_return_type")
            .and_then(|v| match v.view() {
                ValueView::Str(s) => Some(s.to_string()),
                _ => None,
            });
        let mut info = param_defs_to_sig_info(&param_defs, return_type, data.signature_home());
        // Names without declarations are placeholders (`sub { $^a + $:b }`),
        // which take any `Mu` in a routine too.
        if data.param_defs.is_empty() && !data.params.is_empty() {
            for param in &mut info.params {
                param.untyped_is_mu = true;
            }
            info.params.sort_by_key(|param| param.named);
        }
        for param in &mut info.params {
            param.resolved_value_constraint =
                param.type_constraint.as_deref().and_then(captured_constraint);
        }
        if binds_for_accepts {
            info.binder = Some(Value::sub_value(crate::gc::Gc::new(data.clone())));
        }
        // Build the owner sub key for parameter doc comment lookup.
        // Must match the key format the parser's doc table (`parser::decl_doc`) uses:
        // - Subs use "&name" prefix
        // - Methods use "ClassName::name" format
        let owner_key = if !data.name.is_empty() {
            let name = data.name.resolve();
            // Check if the sub is a method (has a non-GLOBAL package context
            // and uses Class::method format in doc comments)
            let pkg = data.package.resolve();
            if !crate::qualified::is_global_package(crate::qualified::known_symbol(&pkg)) {
                Some(
                    crate::qualified::qualified_text(&pkg, &name)
                        .as_str()
                        .to_string(),
                )
            } else {
                Some(format!("&{}", name))
            }
        } else {
            // The line tells them apart (`note_owner_line`).
            Some("&<anon>".to_string())
        };
        let signature = make_signature_value_with_owner(info, owner_key, Some(self));
        // The line tells the parameters of same-named subs apart
        // (`Interpreter::dispatch_why`).
        if let Some(line) = data.source_line {
            crate::runtime::declarator_docs::note_owner_line(&signature, line);
        }
        // The return type the routine's declaring scope resolved (a `my class`,
        // a `constant` alias): `.signature.returns` must be that type object
        // wherever it is asked from (upstream NativeCall's `return_hash_for`).
        if let Some(ty) = data.routine_cell.return_type()
            && let ValueView::Instance { attributes, .. } = signature.view()
        {
            attributes.bind_attr_through("returns", ty);
        }
        if let Some(key) = cache_key {
            cache_sub_signature(key, signature.clone());
        }
        if per_declaration {
            data.routine_cell.remember_signature_object(&signature);
        }
        signature
    }



    /// `.arity` or `.count` (`which`) of a `Signature` value.
    // Cost: O(p), p = signature parameters.
    pub(crate) fn signature_arity_or_count(sig: &Value, which: super::ArityCount) -> Value {
        match crate::value::signature::extract_sig_info(sig) {
            Some(info) => which.of_info(&info),
            None => Value::int(0),
        }
    }




    /// `.arity`/`.count` computed from a list of multi-candidate `Sub` VALUES
    /// (as opposed to re-resolving a name in the registry). Shared by the
    /// `Routine`-value handler (`dispatch_routine_method`, name-based lookup)
    /// and the materialized-dispatcher `Sub`-value handler
    /// (`dispatch_sub_method`, candidates captured at `&name` capture time —
    /// see `resolve_code_var`, accessors_resolve.rs, and
    /// `__mutsu_multi_dispatch_candidates`). Returns `None` only when
    /// `candidates` itself is empty, so a caller can fall through to its own
    /// default; a non-empty `candidates` whose signatures could not be
    /// extracted still answers `Some(0)`, matching the pre-existing
    /// name-based behavior.
    pub(super) fn multi_candidate_arity_count(
        &self,
        candidates: &[Value],
        which: super::ArityCount,
    ) -> Option<Value> {
        if candidates.is_empty() {
            return None;
        }
        let mut infos = Vec::new();
        for candidate in candidates {
            if let ValueView::Sub(data) = candidate.view() {
                let sig = self.sub_signature_value(&data);
                if let Some(info) = extract_sig_info(&sig) {
                    infos.push(info);
                }
            }
        }
        if infos.is_empty() {
            return Some(Value::int(0));
        }
        Some(which.of_candidates(&infos))
    }
}

pub(super) fn collect_named_param_keys(
    param_defs: &[ParamDef],
    out: &mut std::collections::HashSet<String>,
) {
    for pd in param_defs {
        if pd.named {
            if pd.is_parens() {
                if let Some(key) = &pd.type_constraint {
                    out.insert(key.clone());
                }
            } else {
                out.insert(pd.name.clone());
            }
        }
        if let Some(sub) = &pd.sub_signature {
            collect_named_param_keys(sub, out);
        }
    }
}

pub(super) fn has_named_slurpy_param(param_defs: &[ParamDef]) -> bool {
    for pd in param_defs {
        if pd.slurpy && pd.name.starts_with('%') {
            return true;
        }
        if let Some(sub) = &pd.sub_signature
            && has_named_slurpy_param(sub)
        {
            return true;
        }
    }
    false
}

pub(super) fn varref_parts(value: &Value) -> Option<(String, Value)> {
    let (name, inner, _) = value.as_varref()?;
    Some((name.resolve(), inner.clone()))
}

/// The stable identity `sub_signature_value` caches a materialized
/// `Signature` Value under. `SubData::id` is NOT stable for this purpose:
/// a bareword lookup like `&f` (or `.candidates`, or a method MRO lookup)
/// builds a brand new `SubData` -- a fresh id -- on every evaluation, even
/// for the same declared sub/candidate (verified via `.WHERE` returning a
/// different address each time). What IS stable across those rebuilds is
/// the `Arc<CompiledFunction>` / `Arc<CompiledCode>` such a rebuild clones
/// from the registry's own `FunctionDef` (an `Arc::clone`, so the pointee
/// is the exact same allocation) -- and, crucially, that Arc is per
/// DECLARATION, so it also distinguishes between different `multi`
/// candidates that happen to share a name (a name-only key does not: it
/// collapsed every candidate's signature onto whichever was materialized
/// first). Only a callable with neither (e.g. an `.assuming()` wrapper,
/// which intentionally builds a fresh identity per call) falls back to
/// its own `id`, which IS stable for repeated reads of that one wrapper
/// value.
fn sub_signature_cache_key(data: &crate::value::SubData) -> SubSignatureKey {
    if let Some(cr) = &data.compiled_routine {
        SubSignatureKey::from_routine(cr.clone())
    } else if let Some(cc) = &data.compiled_code {
        SubSignatureKey::from_code(cc.clone())
    } else {
        SubSignatureKey::from_id(data.id)
    }
}

pub(super) fn signature_required_positional_count(
    info: &crate::value::signature::SigInfo,
) -> i64 {
    info.params
        .iter()
        .filter(|p| {
            !p.named && !p.slurpy && !p.is_capture && !p.has_default && !p.optional_marker
        })
        .count() as i64
}

pub(super) fn signature_positional_count(
    info: &crate::value::signature::SigInfo,
) -> Option<i64> {
    let mut count = 0i64;
    for p in &info.params {
        if p.named || (p.slurpy && p.sigil == '%') {
            continue;
        }
        if p.slurpy || p.is_capture {
            return None;
        }
        count += 1;
    }
    Some(count)
}

pub(super) fn signature_count_value(info: &crate::value::signature::SigInfo) -> Value {
    match signature_positional_count(info) {
        Some(count) => Value::int(count),
        None => Value::num(f64::INFINITY),
    }
}

pub(super) fn candidate_arity_value(infos: &[crate::value::signature::SigInfo]) -> Value {
    let arity = infos
        .iter()
        .map(signature_required_positional_count)
        .min()
        .unwrap_or(0);
    Value::int(arity)
}

pub(super) fn candidate_count_value(infos: &[crate::value::signature::SigInfo]) -> Value {
    let mut max_count = 0i64;
    for info in infos {
        match signature_positional_count(info) {
            Some(count) => {
                if count > max_count {
                    max_count = count;
                }
            }
            None => return Value::num(f64::INFINITY),
        }
    }
    Value::int(max_count)
}

/// The object id of the candidate a declaration makes, minted on first use.
// Cost: O(1) expected.
fn stable_candidate_id(
    package: crate::symbol::Symbol,
    name: crate::symbol::Symbol,
    fingerprint: u64,
) -> u64 {
    use std::collections::HashMap;
    use std::sync::{Mutex, OnceLock};
    type Key = (crate::symbol::Symbol, crate::symbol::Symbol, u64);
    static IDS: OnceLock<Mutex<HashMap<Key, u64>>> = OnceLock::new();
    let mut ids = IDS
        .get_or_init(Default::default)
        .lock()
        .unwrap_or_else(|poisoned| poisoned.into_inner());
    *ids.entry((package, name, fingerprint))
        .or_insert_with(crate::value::next_instance_id)
}
