use super::args_nominal::takes_named_argument;
use super::matched_defaults::MatchDefaults;
use super::*;
use crate::value::ValueView;

/// The value the `where` clause of `pd` is asked about when `arg` is passed. An
/// `@` parameter binds a Seq through its cached List view (see
/// `bind_param_value`), so the clause sees that List (`:@d! where @d ~~
/// List:D`), and reading it does not use up the Seq: a candidate it refuses
/// leaves the argument whole for the next one (Data::TypeSystem's
/// `has-homogeneous-shape(@l where $_.all ~~ Pair)`).
// Cost: O(1).
fn value_where_sees(pd: &crate::ast::ParamDef, arg: Value) -> Value {
    if !pd.name.starts_with('@') {
        return arg;
    }
    let body = match arg.deref_container().view() {
        ValueView::Seq(body) => std::sync::Arc::clone(&body),
        _ => return arg,
    };
    body.mark_cache_requested();
    Value::seq_list_view(&body)
}

/// The elements a `+a` parameter binds for `args`, where they need no pulling:
/// several arguments as they are, or the elements of a lone array or list.
/// `None` for any other lone argument.
// Cost: O(n), n = arguments, or elements of the lone one.
fn single_argument_list(args: &[Value]) -> Option<Vec<Value>> {
    let mut positional: Vec<Value> = args
        .iter()
        .map(|arg| unwrap_varref_value(arg.clone()))
        .filter(|arg| !arg.is_string_pair_value())
        .collect();
    if positional.len() != 1 {
        return Some(positional);
    }
    match positional.pop()?.view() {
        ValueView::Array(items, kind) if !kind.is_itemized() && !kind.is_lazy() => {
            Some(items.to_vec())
        }
        _ => None,
    }
}

impl Interpreter {
    /// Make a `$/` argument visible to a dispatch-time `where` predicate.
    ///
    /// A capture parameter is represented by the ordinary `/` environment
    /// slot when the candidate is finally called.  The predicate itself runs
    /// in a carrier block before that call frame exists, and its `$<name>` /
    /// `$0` reads therefore need the same capture-shaped slots that a real
    /// regex match installs.  Without this, `multi method m($/ where $<x>)`
    /// cannot select a candidate from a Match argument.
    fn install_match_context_for_where(&mut self, param_name: &str, value: &Value) {
        if param_name != "/" {
            return;
        }
        let Some(positional) = value.match_list() else {
            return;
        };
        let Some(named) = value.match_named() else {
            return;
        };

        self.env
            .insert_sym(crate::symbol::wk::match_var(), value.clone());
        self.reset_capture_env_vars();
        if let ValueView::Array(items, _) = positional.view() {
            for (index, item) in items.iter().enumerate() {
                self.env
                    .insert_sym(crate::symbol::wk::capture_index(index), item.clone());
            }
        }
        if let ValueView::Hash(items) = named.view() {
            for (key, item) in items.iter() {
                self.env.insert(format!("<{}>", key), item.clone());
            }
        }
    }

    /// Truthiness of a `where` constraint body's result. Raku propagates an
    /// exception thrown by the constraint out of the whole dispatch instead of
    /// treating the candidate as a non-match, so it is returned for the
    /// dispatch funnels to raise. A control-flow signal (`return`/`next`/
    /// `last`/...) is not an exception and keeps the "does not match" reading.
    // Cost: as `eval_truthy`.
    pub(crate) fn where_truthy(
        &mut self,
        r: Result<Value, RuntimeError>,
    ) -> Result<bool, RuntimeError> {
        match r {
            Ok(v) => self.eval_truthy_result(&v),
            Err(e) => where_failure(e),
        }
    }

    /// As [`Self::where_truthy`], for a non-block `where` constraint, whose
    /// value is smart-matched against the candidate argument.
    // Cost: O(1) plus the smartmatch.
    pub(crate) fn where_smartmatch(
        &mut self,
        arg: &Value,
        r: Result<Value, RuntimeError>,
    ) -> Result<bool, RuntimeError> {
        match r {
            // An argument out of a container (`:t(@a[0])`) is matched by value.
            Ok(v) => self.vm_try_smart_match(&arg.deref_container(), &v),
            Err(e) => where_failure(e),
        }
    }



    /// Check the source and target types without running a user conversion
    /// unless a trial bind needs the converted value (#25377). The winning
    /// candidate's actual bind performs the conversion and reports failures.
    // Cost: two type checks and at most one conversion.
    fn coercion_dispatch_value(
        &mut self,
        constraint: &str,
        arg: &Value,
        trial_bind: bool,
    ) -> Option<Value> {
        let (target, source) = parse_coercion_type(constraint)?;
        // Rakudo compiles `T(F)` into TWO candidates — one taking `T` directly
        // and one taking `F` and coercing (see `effective_dispatch_constraint`).
        // An argument that is already a `T` therefore binds without any
        // coercion: `multi sub open-xml (IO::Path(Str) $src)` accepts an
        // `IO::Path` as well as a `Str`.
        if self.type_matches_value(target, arg) {
            return Some(arg.clone());
        }
        if let Some(src) = source
            && !self.type_matches_value(src, arg)
        {
            return None;
        }
        // Converting an unhandled Failure throws it, which is for the binding
        // to do: here it would only be marked as handled.
        if !trial_bind
            || crate::value::failure_class::is_failure_value(arg) && !arg.is_failure_handled()
        {
            return Some(arg.clone());
        }
        Some(
            self.try_coerce_value_for_constraint(constraint, arg.clone())
                .unwrap_or_else(|_| arg.clone()),
        )
    }

    pub(in crate::runtime) fn args_match_param_types(
        &mut self,
        args: &[Value],
        param_defs: &[ParamDef],
    ) -> Result<bool, RuntimeError> {
        self.args_match_param_types_inner(args, param_defs, None, None)
    }

    /// As [`Self::args_match_param_types`] for a single (`only`) routine,
    /// matched in its declaring package and compunit
    /// ([`Self::with_candidate_scope`]) so its `where` clauses and defaults
    /// resolve the names they were compiled against, whoever is calling.
    // Cost: O(p + w), p = parameters of `def`, w = the cost of its `where` clauses.
    pub(in crate::runtime) fn args_match_param_types_in_scope(
        &mut self,
        args: &[Value],
        def: &FunctionDef,
    ) -> Result<bool, RuntimeError> {
        self.with_candidate_scope(def, |this| {
            this.args_match_param_types_inner(args, &def.param_defs, None, Some(def.package))
        })
    }

    /// Match a multi candidate in the package and compunit where it was
    /// declared.
    ///
    /// A `where` constraint is compiled and evaluated while the dispatcher is
    /// still selecting a candidate, so no callee routine frame has installed
    /// the candidate's lexical package yet.  Imported routines referenced by
    /// the constraint must nevertheless resolve from that package, just as
    /// they do in the candidate body.
    ///
    /// It is matched in the candidate's declaring compunit too, for the same
    /// reason: a `where` that calls a multi family the candidate's module
    /// imported must see that family, which is scoped to the importing
    /// compunit (#11004), whoever is calling.
    pub(crate) fn args_match_multi_candidate_in_scope(
        &mut self,
        args: &[Value],
        def: &FunctionDef,
        site: &CallSite,
    ) -> Result<bool, RuntimeError> {
        if self.types.candidate_shape_excludes(args, &def.param_defs) {
            return Ok(false);
        }
        let package = def.package;
        // The dispatcher probes candidates and settles a `where` that died
        // only once the winner is known (`dispatch_candidates`), or never (a
        // `nextsame` probe): no `CATCH` outside may run for that exception at
        // its throw site (ADR-19969).
        // A deferral chain matches a candidate whose `where` runs user code
        // only when it reaches it (#20064, #20076); a probe that dies before
        // the winner is known still must not reach an outer `CATCH`.
        let captures = self.candidate_where_captures(def);
        self.with_catch_marker(|this| {
            this.with_candidate_scope(def, |this| {
                this.with_candidate_captures(captures, |this| {
                    this.args_match_param_types_inner(
                        args,
                        &def.param_defs,
                        Some(site),
                        Some(package),
                    )
                })
            })
        })
    }


    /// Run `f` in candidate `def`'s declaring package and compilation unit:
    /// the scope its signature-time code (`where` clauses, defaults) was
    /// compiled in. A def with no recorded source file keeps the current unit.
    pub(crate) fn with_candidate_scope<T>(
        &mut self,
        def: &FunctionDef,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let Some(file) = def.source_file.as_deref() else {
            return self.with_candidate_package(Some(def.package), f);
        };
        self.with_candidate_unit(file, |this| this.with_candidate_package(Some(def.package), f))
    }

    /// Run `f` in the compilation unit of `file`, the scope a candidate's
    /// signature-time code was compiled in, and mark that unit as the one whose
    /// file-scope lexicals a not-yet-framed candidate reads
    /// (`LexicalState::candidate_scope_unit`).
    pub(crate) fn with_candidate_unit<T>(
        &mut self,
        file: &str,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        let unit = self.io.unit_of_source(Some(file));
        let depth = self.routine_stack().len();
        let saved_scope = self.lexicals.candidate_scope_unit.replace((unit, depth));
        let saved_unit = std::mem::replace(&mut self.current_unit, unit);
        let result = f(self);
        self.current_unit = saved_unit;
        self.lexicals.candidate_scope_unit = saved_scope;
        result
    }

    /// The lexical package of the compunit whose multi candidate is being
    /// matched, while no frame of the candidate exists yet (see
    /// `LexicalState::candidate_scope_unit`): its `where` reads the module's
    /// file-scope constants through it, not through the caller's frame.
    // Cost: O(1) when no candidate is being matched; else one unit-package probe.
    pub(crate) fn candidate_scope_lexical_package(&self) -> Option<Symbol> {
        let (unit, depth) = self.lexicals.candidate_scope_unit?;
        (depth == self.routine_stack.len())
            .then(|| self.lexical_package_for_frame(Some(unit)))
            .flatten()
    }

    pub(crate) fn with_candidate_package<T>(
        &mut self,
        package: Option<Symbol>,
        f: impl FnOnce(&mut Self) -> T,
    ) -> T {
        if let Some(package) = package {
            let _package_guard = self.enter_package_guarded_sym(package);
            f(self)
        } else {
            f(self)
        }
    }

    /// Whether the invocant `inv` satisfies the `where` clause of its own
    /// parameter (`multi method m($self where { .ok }:)`), which method
    /// candidate matching otherwise never reads: the positional walk drops the
    /// invocant parameter. A parameter without a `where` accepts.
    // Cost: O(w), w = the cost of the user `where` clause.
    pub(crate) fn invocant_where_accepts(
        &mut self,
        pd: &ParamDef,
        inv: &Value,
        package: Option<Symbol>,
    ) -> Result<bool, RuntimeError> {
        let Some(where_expr) = &pd.where_constraint else {
            return Ok(true);
        };
        let saved = self.env.clone();
        self.env.insert_sym(crate::symbol::wk::topic(), inv.clone());
        // The invocant's `where` reads it as `self`: a scoped record, not an
        // env key (ADR-14843).
        let scope = (pd.name == "self").then(|| self.begin_scoped_invocant(inv.clone()));
        if !pd.name.is_empty() && pd.name != "self" {
            self.env.insert(pd.storage_name().into_owned(), inv.clone());
        }
        let ev = self.eval_param_where_in_candidate_package(pd, package);
        let ok = match where_expr.as_ref() {
            Expr::AnonSub { .. } => self.where_truthy(ev),
            Expr::MethodCall { target, .. }
                if matches!(target.as_ref(), Expr::Var(name) if name == "_") =>
            {
                self.where_truthy(ev)
            }
            _ => self.where_smartmatch(inv, ev),
        };
        if let Some(mark) = scope {
            self.end_scoped_fixtures(mark);
        }
        self.restore_env_preserving_dynamics(saved);
        ok
    }

    fn eval_param_where_in_candidate_package(
        &mut self,
        pd: &ParamDef,
        package: Option<Symbol>,
    ) -> Result<Value, RuntimeError> {
        self.keeping_call_arg_sources(|this| {
            this.with_candidate_package(package, |this| this.eval_param_where_value(pd, false))
        })
    }

    /// Run `f`, code of a candidate being matched or of a parameter's type,
    /// and keep the caller's argument names and their slots: a call it makes
    /// (`where !.defined`) would drop them, and the winning candidate's `is
    /// rw` parameters bind through them.
    // Cost: O(1) beyond `f`.
    pub(super) fn keeping_call_arg_sources<T>(&mut self, f: impl FnOnce(&mut Self) -> T) -> T {
        let sources = self.dispatch.call_arg_sources.clone();
        let slots = std::mem::take(&mut self.dispatch.call_arg_source_slots);
        let result = f(self);
        self.dispatch.call_arg_sources = sources;
        self.dispatch.call_arg_source_slots = slots;
        result
    }

    /// The value of omitted `pd`'s default in the candidate's package. A match
    /// evaluates it once, and `defaults` keeps it for the winner's bind.
    // Cost: O(d) beyond running the default, d = the defaults evaluated so far.
    fn match_param_default(
        &mut self,
        pd: &ParamDef,
        default_expr: &Expr,
        package: Option<Symbol>,
        defaults: &mut MatchDefaults,
    ) -> Result<Value, RuntimeError> {
        if let Some(value) = defaults.get(pd) {
            return Ok(value);
        }
        let value = self.keeping_call_arg_sources(|this| {
            this.with_candidate_package(package, |this| this.eval_param_default(pd, default_expr))
        })?;
        defaults.record(pd, &value);
        Ok(value)
    }

    /// Whether matching a call that omits `pd` evaluates its default because
    /// its type is a `subset`.
    // Cost: O(n), n = the length of the type's name.
    fn matches_default_against_subset(&self, pd: &ParamDef) -> bool {
        pd.default.is_some()
            && !pd.name.starts_with(['@', '%'])
            && pd.type_constraint.as_deref().is_some_and(|constraint| {
                self.types
                    .constraint_is_subset(crate::runtime::dispatch::constraint_base_name(
                        crate::runtime::types::strip_type_smiley(constraint).0,
                    ))
            })
    }

    /// Bind every named parameter declared before `upto` into the (scoped,
    /// rolled-back) match env: a supplied one to its argument, an absent one
    /// to its own default. A later parameter's default or `where` reads them
    /// by name, exactly as the binder that runs after dispatch would see them.
    // Cost: O(p * a), p = named params before `upto`, a = named arguments
    // (plus evaluating the absent ones' defaults).
    fn bind_earlier_named_params(
        &mut self,
        param_defs: &[ParamDef],
        upto: &ParamDef,
        named_args: &[(String, Value)],
        package: Option<Symbol>,
        defaults: &mut MatchDefaults,
    ) {
        for sib in param_defs.iter().filter(|p| p.named) {
            if std::ptr::eq(sib, upto) {
                break;
            }
            if sib.name.is_empty() {
                continue;
            }
            let supplied = named_args
                .iter()
                .find(|(k, _)| sib.answers_named_key(k))
                .map(|(_, v)| v.clone());
            let value = match (supplied, &sib.default) {
                (Some(v), _) => v,
                (None, Some(default_expr)) => {
                    match self.match_param_default(sib, default_expr, package, defaults) {
                        Ok(v) => v,
                        Err(_) => continue,
                    }
                }
                (None, None) => crate::runtime::types::missing_optional_param_value(sib),
            };
            // `:V($version)` is read as `$version`.
            if let Some(leaf) = super::binding_signature::rename_leaf_value_name(sib)
                && !leaf.is_empty()
            {
                self.env.insert(leaf, value.clone());
            }
            self.env.insert(sib.name.clone(), value);
        }
    }

    fn args_match_param_types_inner(
        &mut self,
        args: &[Value],
        param_defs: &[ParamDef],
        multi_site: Option<&CallSite>,
        candidate_package: Option<Symbol>,
    ) -> Result<bool, RuntimeError> {
        if let Some(verdict) =
            self.args_match_simple_positional(args, param_defs, multi_site, candidate_package)?
        {
            return Ok(verdict);
        }
        let saved_env = self.env.clone();
        // The outer per-arg `bind_param_value` below only exists so that a
        // *later* param's `where {...}` / sub-signature / code-signature can
        // reference earlier params by name (each such check already does its own
        // local env snapshot+bind+restore). When no param has such a constraint
        // the binds are pure waste, and because the env is copy-on-write the
        // first bind `make_mut`-deep-copies the whole (shared) env on every
        // dispatch type-check -- the dominant bench-class cost. Skip just the
        // binds in that case. The env snapshot/restore is kept unconditionally so
        // any env mutation from coercion/subset type checks is still rolled back.
        let needs_outer_bind = param_defs.iter().any(|pd| {
            pd.where_constraint.is_some()
                || pd.sub_signature.is_some()
                || pd.outer_sub_signature.is_some()
                || pd.code_signature.is_some()
                || self.matches_default_against_subset(pd)
        });
        let mut defaults = MatchDefaults::default();
        // When binds DO happen, do them in a *scoped child* overlay rather than
        // in the flat env. Both costs the flat env charges are proportional to
        // the whole env: the first `insert` `make_mut`-deep-copies every entry,
        // and the rollback below (`restore_env_preserving_dynamics`) then walks
        // every entry again looking for dynamic-variable writes. A child overlay
        // starts empty and shares the parent by `Arc`, so the bind is O(binds)
        // and the rollback walks only what this match actually wrote — and the
        // per-`where`-clause snapshot/restore pairs nested inside inherit the
        // same small overlay for free.
        //
        // This is the shape a `where`-constrained multi pays for on EVERY
        // candidate: `Crane`'s 17-candidate `in()` / 7-candidate `exists-key()`
        // protos re-ran both O(env) scans per candidate per call, which is what
        // made `Config::TOML` 12x slower than rakudo
        // ([#7858](https://github.com/tokuhirom/mutsu/issues/7858)).
        if needs_outer_bind {
            self.env = crate::env::Env::scoped_child(saved_env.clone());
        }
        let result = (|| {
            // A slurpy hash (`*%o`) collects *named* arguments, so it is neither
            // a positional parameter nor a positional variadic: `sub f(Str $a,
            // Str $b = '', *%o)` still accepts at most two positionals. Counting
            // it as a positional slurpy let such a candidate match any argument
            // count at all -- which is how Test::Util's
            // `our sub run(Str $code, Str $input = '', *%o)` became a live
            // candidate for the builtin `run`.
            let positional_params: Vec<&ParamDef> = param_defs
                .iter()
                .filter(|p| !(p.named || p.slurpy && p.name.starts_with('%')))
                .collect();
            // A `Pair` (interned String key) is a *named* argument (`a => 1`,
            // `:a(1)`); a `ValuePair` (general key) is a *positional* argument
            // produced by the parser's `PositionalPair` (a computed/quoted-key
            // pair or a space-parenthesized `f (a => 1)`), so it counts toward the
            // positional arity here. Without this, `multi q($x)` fails to match
            // `q("a" => 1)` / `q (a => 1)` (0 positional args counted).
            //
            // Positional parameters are matched against the *positional* argument
            // slots, not the raw ones: a named argument written before a
            // positional (`f(:x(1), 7)` — which is what forwarding a capture after
            // adding a named, `f(:x(1), |c)`, produces) would otherwise shift every
            // positional param onto the wrong slot and no candidate would match.
            let positional_indices: Vec<usize> = args
                .iter()
                .enumerate()
                .filter(|(_, arg)| !arg.unwrap_varref().is_string_pair_value())
                .map(|(idx, _)| idx)
                .collect();
            let positional_arg_count = positional_indices.len();
            // Every named argument, in call order. A variadic positional (`*@a`,
            // `|c`, a capture subsignature) is handed the positionals from its own
            // index onward *plus* these, mirroring how a capture carries both
            // parts.
            let named_args: Vec<Value> = args
                .iter()
                .filter(|arg| arg.unwrap_varref().is_string_pair_value())
                .cloned()
                .collect();
            // Rakudo drops a candidate on a named argument it does not take
            // before it binds any parameter.
            if named_args
                .iter()
                .any(|arg| !takes_named_argument(param_defs, arg))
            {
                return Ok(false);
            }
            let remaining_args = |from_positional: usize| -> Vec<Value> {
                let mut out: Vec<Value> = positional_indices
                    .get(from_positional..)
                    .unwrap_or(&[])
                    .iter()
                    .map(|&idx| args[idx].clone())
                    .collect();
                out.extend(named_args.iter().cloned());
                out
            };
            let mut required_positional_count = 0usize;
            let mut positional_max_count = 0usize;
            let mut has_variadic_positional = false;
            for pd in &positional_params {
                let is_capture_param =
                    pd.name == "_capture" || (pd.slurpy && pd.sigilless && !pd.onearg);
                let is_subsig_capture = pd.is_capture_subsignature();
                if pd.is_variadic() || is_capture_param || is_subsig_capture {
                    has_variadic_positional = true;
                    continue;
                }
                positional_max_count += 1;
                if pd.default.is_none() && !pd.optional_marker {
                    required_positional_count += 1;
                }
            }
            if positional_arg_count < required_positional_count {
                return Ok(false);
            }
            if !has_variadic_positional && positional_arg_count > positional_max_count {
                return Ok(false);
            }
            // `p` walks the *positional* argument slots; `arg_idx` is the raw
            // `args` index of the slot `p` names (they differ as soon as a named
            // argument is written before a positional).
            let mut p = 0usize;
            for (pd_index, &pd) in positional_params.iter().enumerate() {
                // The type of `Int +x` and `Int +` constrains nothing.
                let untyped = (pd.onearg && pd.sigilless && pd.type_constraint.is_some())
                    .then(|| ParamDef {
                        type_constraint: None,
                        ..pd.clone()
                    });
                let pd = untyped.as_ref().unwrap_or(pd);
                let arg_idx = positional_indices.get(p).copied();
                let is_capture_param =
                    pd.name == "_capture" || (pd.slurpy && pd.sigilless && !pd.onearg);
                let is_subsig_capture = pd.is_capture_subsignature();
                let arg_for_checks: Option<Value> = if pd.is_variadic() || is_capture_param {
                    if is_capture_param {
                        // |c capture params preserve both positional and named parts.
                        let mut positional = Vec::new();
                        let mut named = ValueMap::default();
                        let remaining = remaining_args(p);
                        for arg in &remaining {
                            let arg = unwrap_varref_value(arg.clone());
                            if let ValueView::Pair(key, val) = arg.view() {
                                named.insert(key.clone(), val.clone());
                            } else {
                                positional.push(arg);
                            }
                        }
                        Some(Value::capture(positional, named))
                    } else {
                        // For single-star slurpy (*@), flatten list arguments but preserve
                        // itemized Arrays ($[...] / .item) as single positional values.
                        let mut items = Vec::new();
                        let mut lazy_slots = Vec::new();
                        let mut remaining = remaining_args(p);
                        // `+a` keeps several arguments, and the elements of a
                        // lone list, as they are.
                        if let Some(list) = pd.onearg.then(|| single_argument_list(&remaining)).flatten() {
                            items = list;
                            remaining.clear();
                        }
                        for arg in &remaining {
                            let arg = unwrap_varref_value(arg.clone());
                            // A named argument (`:with<x>`) is not part of
                            // `*@b`, so a `where .all ~~ Callable` on it must
                            // not see the Pair.
                            if !pd.double_slurpy && arg.is_string_pair_value() {
                                continue;
                            }
                            // The binder flattens an Array/Hash subclass instance
                            // as well.
                            let arg = match self.subclass_storage_list(&arg) {
                                Some(list) if !pd.double_slurpy => list,
                                _ => arg,
                            };
                            if !pd.double_slurpy {
                                self.pull_argument_seq(&arg, true)?;
                                self.pull_nested_slurpy_seqs(&arg, false)?;
                                if super::slurpy_lazy::collect_lazy_slurpy_arg(
                                    &arg,
                                    &mut items,
                                    &mut lazy_slots,
                                ) {
                                    continue;
                                }
                                if matches!(
                                    arg.view(),
                                    ValueView::Array(..)
                                        | ValueView::Range(..)
                                        | ValueView::RangeExcl(..)
                                        | ValueView::RangeExclStart(..)
                                        | ValueView::RangeExclBoth(..)
                                        | ValueView::GenericRange { .. }
                                        | ValueView::Seq(..)
                                        | ValueView::HyperSeq(..)
                                        | ValueView::RaceSeq(..)
                                        | ValueView::Slip(..)
                                ) || (matches!(arg.view(), ValueView::Hash(..))
                                    && !arg.hash_is_itemized())
                                {
                                    // A non-itemized Hash flattens into its Pairs
                                    // like the binder does, so a sub-signature on
                                    // the slurpy sees the same list in dispatch.
                                    flatten_into_slurpy(&[arg], &mut items);
                                    continue;
                                }
                            }
                            // An `is rw` call's Proxy is fetched when it binds
                            // a slurpy, so the `where` clause sees its value.
                            items.push(if arg.is_proxy_value() {
                                self.auto_fetch_proxy(&arg).unwrap_or(arg)
                            } else {
                                arg
                            });
                        }
                        Some(if lazy_slots.is_empty() && pd.onearg && pd.sigilless {
                            Value::array(items)
                        } else if lazy_slots.is_empty() {
                            Value::real_array(items)
                        } else {
                            Self::lazy_literal_with_slipped_tail(items, &lazy_slots, true)
                        })
                    }
                } else if pd.name.starts_with('@') || pd.name.starts_with('%') {
                    arg_idx.and_then(|idx| args.get(idx).cloned().map(unwrap_varref_value))
                } else if is_subsig_capture {
                    let remaining = remaining_args(p);
                    Some(sub_signature_target_from_remaining_args(
                        &remaining
                            .into_iter()
                            .map(unwrap_varref_value)
                            .collect::<Vec<_>>(),
                    ))
                } else {
                    arg_idx.and_then(|idx| args.get(idx).cloned().map(unwrap_varref_value))
                };
                // A `ContainerRef` argument type-checks by its CONTENTS. Raku
                // constrains the value a container holds, never the container:
                // `multi mm(Int $y is rw)` matches `mm($c.v)` for an `is rw`
                // attribute accessor, and equally an argument that is some other
                // routine's returned location (`mm(f($a))` for
                // `sub f(\x) is raw { x }`). Without this the candidate scan
                // rejected every typed signature and reported
                // "Cannot resolve caller mm(Int:D)" — naming the very type it
                // had just refused to match, because the *message* derefs and
                // the matcher did not.
                let mut arg_for_checks = arg_for_checks.map(|v| v.deref_container());
                // A `Proxy` argument (an array element `:=`-bound to one, an
                // `is rw` accessor's result) is checked by what its FETCH
                // answers, as the binder does; `Mu` keeps the Proxy itself. An
                // `is rw`/`is raw` parameter binds the Proxy, but its type is
                // checked against the fetched value all the same.
                if let Some(v) = &arg_for_checks
                    && v.is_proxy_value()
                    && pd.type_constraint.as_deref().is_some_and(|tc| tc != "Mu")
                    && let Ok(fetched) = self.auto_fetch_proxy(v)
                {
                    arg_for_checks = Some(fetched);
                }
                // A reference to a `Buf` element or a QuantHash weight is no
                // object of its own: every parameter checks what it reads.
                if let Some(value) = arg_for_checks
                    .as_ref()
                    .and_then(crate::vm::vm_element_reference::fetch_element_ref)
                {
                    arg_for_checks = Some(value);
                }
                // Whether an actual argument was passed for this param (vs. an
                // unsupplied optional filled with its type object below). It
                // decides which value a `where` post-constraint is tested
                // against: the argument, the evaluated default, or the nominal
                // type object an omitted optional binds.
                let arg_was_supplied = arg_for_checks.is_some();
                if arg_for_checks.is_none()
                    && !pd.required
                    && !pd.name.is_empty()
                    && !is_capture_param
                    && !is_subsig_capture
                {
                    // With no default, the parameter binds its implicit
                    // default (the nominal type object -- a subset's refinee),
                    // which a subset constraint must accept. A defaulted one
                    // binds its default instead, which is only evaluated at
                    // bind time, so the stand-in here is the constraint's own
                    // type object and the nominal check stays a no-op
                    // (`multi xz(CAT $x = * <=> *)`, roast S12-subset/multi-dispatch.t).
                    let mut missing = if pd.default.is_some() {
                        crate::runtime::types::missing_optional_param_value(pd)
                    } else {
                        self.omitted_optional_param_value(pd)
                    };
                    if let Some(constraint) = &pd.type_constraint
                        && (pd.name.starts_with('@') || pd.name.starts_with('%'))
                    {
                        let info = Self::parse_container_constraint(&pd.name, constraint);
                        missing = self.tag_container_metadata(missing, info);
                    }
                    // A defaulted parameter typed by a `subset` is a bind
                    // check in rakudo: the dispatcher trial-binds it, default
                    // included, and a default the subset rejects makes the
                    // candidate a non-match (#14159: `multi method right(BB $b
                    // = $!content)` loses `.right` to a sibling `multi method
                    // right`). Only a subset is evaluated here, so a plain
                    // typed default still binds (and dies) at bind time.
                    if let Some(default_expr) = pd.default.as_ref()
                        && self.matches_default_against_subset(pd)
                        && let Ok(default) = self.match_param_default(
                            pd,
                            default_expr,
                            candidate_package,
                            &mut defaults,
                        )
                        && !default.is_nil()
                    {
                        missing = default;
                    }
                    arg_for_checks = Some(missing);
                }
                // For multi-dispatch: `is rw` params require a writable variable argument.
                // Check VarRef wrapping (function calls) and pending arg sources
                // (which may be set for method calls via arg_sources_idx).
                if pd.traits.iter().any(|t| t == "rw") {
                    let raw_arg = arg_idx.and_then(|idx| args.get(idx));
                    let is_varref = raw_arg
                        .map(|a| varref_from_value(a).is_some())
                        .unwrap_or(false);
                    let has_arg_source = arg_idx.is_some_and(|idx| {
                        self.dispatch.call_arg_sources
                            .as_ref()
                            .and_then(|sources| sources.get(idx))
                            .and_then(|name| name.as_ref())
                            .is_some()
                    });
                    // A bare `ContainerRef` IS a writable lvalue even without a
                    // source name — the binder says exactly that
                    // (`binding_signature.rs`'s "A bare `ContainerRef` cell ...
                    // IS a writable lvalue even without a source variable
                    // name") — so the dispatch gate must agree, or a candidate
                    // the binder would happily bind is never reached.
                    // A read-only cell is not one: a routine's plain parameter
                    // returned bare is its read-only Scalar (#17094), which an
                    // `is rw` parameter refuses (#20137).
                    // A missing element is the container its first write makes
                    // (`f(%h<x>) = 5`).
                    let is_container = raw_arg.is_some_and(|a| {
                        let a = a.unwrap_varref();
                        a.hash_entry_ref_denotes_container()
                            || matches!(
                                a.view(),
                                ValueView::ContainerRef(cell) if !cell.is_readonly()
                            )
                    });
                    // A `Proxy` (an `is rw` method's result) is itself a writable lvalue.
                    let is_proxy = raw_arg
                        .map(|a| unwrap_varref_value(a.clone()).is_proxy_value())
                        .unwrap_or(false);
                    if !is_varref && !has_arg_source && !is_container && !is_proxy {
                        return Ok(false);
                    }
                    // A `$x is raw` parameter bound to a literal holds the value
                    // itself, so forwarding `$x` supplies no container either.
                    // The source name is derived exactly as the binder derives
                    // it (`binding_signature.rs`'s `arg_source_name`): a
                    // `VarRef`'s own name first, then the pending call-site
                    // source. A user-defined infix operand arrives as a
                    // `VarRef` with no pending source, so consulting only the
                    // latter let a readonly operand (`:from($lang)` forwarded
                    // as `$x eq $lang`) select the `is rw` candidate that the
                    // binder then rejected, instead of its readonly sibling
                    // (#19724, Red's `infix:<eq>` pair).
                    if (is_varref || has_arg_source) && !is_container && !is_proxy {
                        let varref_name =
                            raw_arg.and_then(|a| varref_from_value(a).map(|(name, _)| name));
                        let source_name = varref_name.as_deref().or_else(|| {
                            arg_idx
                                .and_then(|idx| {
                                    self.dispatch.call_arg_sources
                                        .as_ref()
                                        .and_then(|sources| sources.get(idx))
                                        .and_then(|name| name.as_deref())
                                })
                        });
                        // The invocant is a frame fixture, not a caller variable.
                        // Its source spelling can look like a VarRef even though
                        // the binder cannot alias it to an `is rw` parameter.
                        let frame_self = source_name == Some("self")
                            && self.frame_fixture_value(crate::symbol::wk::self_()).is_some();
                        let source_readonly = frame_self
                            || source_name.is_some_and(|name| self.name_is_readonly_binding(name));
                        if source_readonly {
                            return Ok(false);
                        }
                    }
                }
                if let Some(literal) = &pd.literal_value {
                    if let Some(arg) = arg_for_checks.as_ref() {
                        if arg != literal {
                            return Ok(false);
                        }
                    } else {
                        return Ok(false);
                    }
                }
                if arg_for_checks.is_none()
                    && !pd.slurpy
                    && !is_capture_param
                    && !is_subsig_capture
                    && pd.default.is_none()
                    && !pd.optional_marker
                {
                    return Ok(false);
                }
                // A coercion parameter's `where` (and sub-/code-signature) runs
                // against the COERCED value in rakudo, not the raw argument:
                // `IO::Path(Str) $s where :f` calls `.f` on the IO::Path.
                // Filled in by the type-constraint block below, applied to
                // `arg_for_checks` once its borrow of it has ended.
                let mut coerced_for_checks: Option<Value> = None;
                // Bind the `::T` capture before the nominal checks below, so a
                // parameter that carries both (`::T Foo:D $x`) gets both (#7984).
                if let Some(captured_name) = pd.captured_type_name()
                    && let Some(arg) = arg_for_checks.as_ref()
                {
                    let arg = arg.clone();
                    self.bind_type_capture(captured_name, &arg);
                }
                if let Some(constraint) = &pd.type_constraint
                    && let Some(arg) = arg_for_checks.as_ref()
                {
                    let mut resolved_constraint = self.resolved_param_constraint(pd, constraint);
                    // An unsupplied optional binds its default (or, with no
                    // default, the bare type object), and `arg_for_checks` above
                    // stands in the type object either way. A `:D` smiley tested
                    // against that stand-in would reject a candidate raku
                    // happily selects — `multi method new(Int:D $code = 200)`
                    // matches `.new()`, and even `Int:D $x?` matches at dispatch
                    // and only fails later, at bind time. So drop the
                    // definedness smiley when nothing was passed; the nominal
                    // type still discriminates candidates.
                    if !arg_was_supplied {
                        let (base, smiley) =
                            crate::runtime::types::strip_type_smiley(&resolved_constraint);
                        if smiley.is_some() {
                            resolved_constraint = base.to_string();
                        }
                    }
                    let resolved_constraint = resolved_constraint;
                    if pd.name.starts_with('&') {
                        if !self.type_matches_value("Callable", arg) {
                            return Ok(false);
                        }
                        let Some(return_type) = self.callable_return_type(arg) else {
                            return Ok(false);
                        };
                        if !self.type_matches_value(
                            &resolved_constraint,
                            &Value::package(Symbol::intern(&return_type)),
                        ) {
                            return Ok(false);
                        }
                    }
                    let source_name = arg_idx
                        .and_then(|idx| args.get(idx))
                        .and_then(varref_from_value)
                        .map(|(source_name, _)| source_name)
                        .or_else(|| {
                            arg_idx.and_then(|idx| {
                                self.dispatch.call_arg_sources
                                    .as_ref()
                                    .and_then(|sources| sources.get(idx))
                                    .and_then(|name| name.as_ref())
                                    .cloned()
                            })
                        });
                    let source_varref = arg_idx
                        .and_then(|idx| args.get(idx))
                        .filter(|arg| arg.is_varref());
                    // Only an `@`/`%` parameter compares the source's
                    // declared type; asking it for any other parameter read a
                    // scalar's record by name on every typed call (ADR-21148).
                    let source_constraint = if !pd.name.starts_with(['@', '%']) {
                        None
                    } else {
                        match source_varref {
                        Some(varref) => varref
                            .as_varref()
                            .and_then(|(name, _, _)| self.varref_type_constraint(varref, name)),
                        None => source_name.as_deref().and_then(|source_name| {
                            self.var_type_constraint(source_name).or_else(|| {
                                self.var_type_constraint(
                                    source_name.trim_start_matches(['$', '@', '%', '&']),
                                )
                            })
                        }),
                        }
                    };
                    if crate::qualified::is_type_capture(&resolved_constraint) {
                        // `::?CLASS` / `::?ROLE` / `::(expr)`: bound above, and
                        // never a nominal check.
                    } else if pd.is_type_only()
                        && (!self.is_resolvable_type(&resolved_constraint)
                            || self.names_value_constant(&resolved_constraint))
                    {
                        // Bare identifier param (e.g., enum value) -- resolve from env and compare.
                        // An enum key's bare spelling lives in the enum-key namespace
                        // (#7914), so ask that first: the plain `env` key is a
                        // same-named `$`-scalar's storage and never the enum value.
                        if !self.type_only_param_value_matches(pd, &resolved_constraint, arg) {
                            return Ok(false);
                        }
                    } else if pd.name.starts_with('&') {
                        // Callable return-type matching was handled above.
                    } else if pd.name.starts_with('@') || pd.name.starts_with('%') {
                        if !self.typed_container_param_matches(
                            &pd.name,
                            &resolved_constraint,
                            arg,
                            source_name.as_deref(),
                            source_constraint.as_deref(),
                        ) && self
                            .typed_container_param_expected(&pd.name, &resolved_constraint)
                            .is_some()
                        {
                            return Ok(false);
                        }
                    } else if is_coercion_constraint(&resolved_constraint) {
                        let Some(value) =
                            self.coercion_dispatch_value(&resolved_constraint, arg, needs_outer_bind)
                        else {
                            return Ok(false);
                        };
                        coerced_for_checks = Some(value);
                    } else if let Some(accepts) = rakuast_node_accepts(&resolved_constraint, arg) {
                        debug_assert_eq!(
                            accepts,
                            self.param_constraint_accepts(&resolved_constraint, arg)
                                .unwrap_or(accepts),
                            "the RakuAST hierarchy answer for {resolved_constraint} disagrees \
                             with the general matcher"
                        );
                        if !accepts {
                            return Ok(false);
                        }
                    } else if (arg_was_supplied
                        && multi_site.is_some_and(|site| {
                            !self.native_dispatch_arg_matches(
                                &resolved_constraint,
                                args,
                                arg_idx,
                                site,
                            )
                        }))
                        || !self.param_constraint_accepts(&resolved_constraint, arg)?
                    {
                        return Ok(false);
                    }
                }
                if let Some(coerced) = coerced_for_checks {
                    arg_for_checks = Some(coerced);
                }
                // Implicit Any constraint: untyped $ parameters reject Junction type objects.
                // An omitted parameter binds its own default, `Mu` in a block.
                if arg_was_supplied
                    && pd.type_constraint.is_none()
                    && !pd.name.starts_with('@')
                    && !pd.name.starts_with('%')
                    && !pd.name.starts_with('&')
                    && !pd.slurpy
                    && let Some(arg) = arg_for_checks.as_ref()
                    && !self.type_matches_value("Any", arg)
                {
                    return Ok(false);
                }
                // Sigil-based dispatch: @ params require Positional args
                if pd.name.starts_with('@')
                    && !pd.slurpy
                    && pd.type_constraint.is_none()
                    && let Some(arg) = arg_for_checks.as_ref()
                    && (arg.is_iteration_buffer_view()
                        || !matches!(arg.view(), ValueView::Array(..) | ValueView::Slip(..)))
                    && !self.binds_to_positional_param(arg)
                {
                    return Ok(false);
                }
                // Sigil-based dispatch: % params require Associative args
                if pd.name.starts_with('%')
                    && !pd.slurpy
                    && pd.type_constraint.is_none()
                    && let Some(arg) = arg_for_checks.as_ref()
                    && !matches!(arg.view(), ValueView::Hash(..))
                    && !self.type_matches_value("Associative", arg)
                {
                    return Ok(false);
                }
                if pd.name.starts_with('&')
                    && let Some(arg) = arg_for_checks.as_ref()
                    && !self.type_matches_value("Callable", arg)
                {
                    return Ok(false);
                }
                if let Some((sig_params, sig_ret)) = &pd.code_signature {
                    let Some(arg) = arg_for_checks.as_ref() else {
                        return Ok(false);
                    };
                    if !code_signature_matches_value(self, sig_params, sig_ret, arg) {
                        return Ok(false);
                    }
                }
                // An unsupplied parameter is checked against the value it
                // would actually bind, exactly as the binder does: the
                // evaluated *default* when it has one -- which is how a multi
                // can select a candidate purely on its defaulted parameter
                // (`multi method message(Str:D $c where { $_ eq 'INTM' } = $.classifier)`)
                // -- and otherwise the nominal type object an omitted optional
                // binds. Skipping either made every such candidate match, so the
                // first one declared always won (#8089). Dispatch and binding
                // have to agree here, or a candidate is selected and then dies
                // binding the very call it was selected for.
                // Only a `where` clause consumes this, so it is evaluated only
                // when there is one. Evaluating it unconditionally ran every
                // candidate's default once per dispatch, in a scope where the
                // *earlier* parameters are not bound yet -- so a default that
                // reads a sibling (`multi m(Str $c, $d = $c ~ "!")`) saw an
                // unbound `$c` and emitted a spurious "Use of Nil in string
                // context" for a value that was then thrown away (#8078).
                let where_default = if pd.where_constraint.is_some()
                    && !arg_was_supplied
                    && let Some(default_expr) = pd.default.as_ref()
                {
                    self.match_param_default(pd, default_expr, candidate_package, &mut defaults)
                        .ok()
                } else {
                    None
                };
                if let Some(where_expr) = &pd.where_constraint
                    && let Some(arg) = where_default.as_ref().or(arg_for_checks.as_ref())
                    && let Some(ok) = super::where_int_predicate::answer(where_expr, &pd.name, arg)
                {
                    if !ok {
                        return Ok(false);
                    }
                } else if let Some(where_expr) = &pd.where_constraint {
                    let Some(arg) = where_default.or_else(|| arg_for_checks.clone()) else {
                        return Ok(false);
                    };
                    let arg = &value_where_sees(pd, arg);
                    let saved = self.env.clone();
                    self.install_match_context_for_where(&pd.name, arg);
                    self.env.insert_sym(crate::symbol::wk::topic(), arg.clone());
                    // Bind the parameter name so that `where {$param ...}` can
                    // reference it during dispatch matching.
                    self.env.insert(pd.storage_name().into_owned(), arg.clone());
                    let ok = match where_expr.as_ref() {
                        Expr::AnonSub { body, .. } => {
                            // Bind placeholder params (e.g. `$^n`) to the single
                            // value under test so `where { $^n < 0 }` works. The
                            // placeholder is read-only (a `where`-block parameter),
                            // so `where { $^x = ... }` dies.
                            let mut ph_keys: Vec<String> = Vec::new();
                            for ph in crate::ast::collect_placeholders(body)
                                .iter()
                                .chain(crate::ast::collect_where_assign_placeholders(body).iter())
                            {
                                let key = ph
                                    .trim_start_matches(|c: char| "$@%&".contains(c))
                                    .to_string();
                                if !ph_keys.contains(&key) {
                                    ph_keys.push(key);
                                }
                            }
                            for key in &ph_keys {
                                self.env.insert(key.clone(), arg.clone());
                                self.lexicals.mark_readonly(key);
                            }
                            let r = {
                                let ev = self
                                    .eval_param_where_in_candidate_package(pd, candidate_package);
                                self.where_truthy(ev)
                            };
                            for key in &ph_keys {
                                self.lexicals.unmark_readonly(key);
                            }
                            r
                        }
                        Expr::MethodCall { target, .. } if matches!(target.as_ref(), Expr::Var(name) if name == "_") =>
                        {
                            let ev =
                                self.eval_param_where_in_candidate_package(pd, candidate_package);
                            self.where_truthy(ev)
                        }
                        _ => {
                            let ev =
                                self.eval_param_where_in_candidate_package(pd, candidate_package);
                            self.where_smartmatch(arg, ev)
                        }
                    };
                    // Keep the where clause's dynamic-variable side effects
                    // across the bindings rollback (A01-limits/misc.t).
                    self.restore_env_preserving_dynamics(saved);
                    if !ok? {
                        return Ok(false);
                    }
                }
                // The value is taken apart once its own `where` accepted it.
                if let Some(sub_params) = &pd.sub_signature {
                    let Some(arg) = arg_for_checks.as_ref() else {
                        return Ok(false);
                    };
                    match sub_signature_matches_value(self, sub_params, arg) {
                        Ok(true) => {}
                        Ok(false) => return Ok(false),
                        // The types of all parameters are checked before any
                        // argument is taken apart.
                        Err(refused) => {
                            let later = positional_params.iter().skip(pd_index + 1);
                            let args = positional_indices.iter().skip(p + 1).map(|&i| &args[i]);
                            return if self.nominal_types_accept(later.copied().zip(args)) {
                                Err(refused)
                            } else {
                                Ok(false)
                            };
                        }
                    }
                    // A later parameter's `where` may name what this
                    // destructure bound (`:left($rl) where { compare $ll, $rl }`).
                    if needs_outer_bind {
                        super::signature::bind_sub_signature_names_for_dispatch(
                            self, sub_params, arg,
                        );
                    }
                    // `is rw` narrowing for subsignature params: an `is rw`
                    // parameter only binds to a writable variable argument, so a
                    // candidate whose subsignature requires `is rw` must not match
                    // a literal/constant argument.  Map each positional subsignature
                    // param to the corresponding raw positional arg (the subsignature
                    // consumes the capture's positional args in order, starting at
                    // this param's own positional slot).
                    let raw_start = positional_indices.get(p).copied().unwrap_or(args.len());
                    if !self.dispatch.sub_signature_rw_args_writable(sub_params, args, raw_start) {
                        return Ok(false);
                    }
                }
                if needs_outer_bind
                    && let Some(arg) = arg_for_checks.as_ref()
                    && !pd.name.is_empty()
                    && pd.name != "_capture"
                    && !pd.is_parens()
                    && !pd.is_bare_type_capture()
                {
                    // Under the storage name: a sigilless `\n` is the term key
                    // a later parameter's `where` reads (`Int \k where * == n`).
                    self.bind_param_value(&pd.storage_name(), arg.clone());
                }
                if is_subsig_capture {
                    p = positional_indices.len();
                } else if !pd.slurpy {
                    p += 1;
                }
            }
            // Build map of named args for checking required params and where constraints
            let named_args: Vec<(String, Value)> = args
                .iter()
                .filter_map(|a| {
                    let a = a.unwrap_varref();
                    if !a.is_string_pair_value() {
                        return None;
                    }
                    if let ValueView::Pair(key, val) = a.view() {
                        Some((key.clone(), val.clone()))
                    } else {
                        None
                    }
                })
                .collect();
            for pd in param_defs.iter().filter(|pd| pd.named) {
                // Every external key this parameter answers to. The sigil and any
                // twigil are stripped (an attribute-binding named param `:$!size`
                // / `:$.size` has external key `size`), and an aliased param
                // (`:s(:$sort)`) matches either spelling — see
                // `ParamDef::named_external_keys`.
                let arg_val = named_args
                    .iter()
                    .find(|(k, _)| pd.answers_named_key(k))
                    .map(|(_, v)| v.clone());

                // Check required named params have corresponding args
                if pd.required && pd.default.is_none() && arg_val.is_none() {
                    return Ok(false);
                }

                // A named `is rw` param, like a positional one, only binds a
                // writable argument (`:x($var)`); a literal `:x(5)` makes the
                // candidate inapplicable so a sibling `is copy` multi wins.
                if arg_val.is_some() && pd.traits.iter().any(|t| t == "rw") {
                    let writable = args.iter().enumerate().any(|(idx, a)| {
                        let inner = a.unwrap_varref();
                        let ValueView::Pair(key, val) = inner.view() else {
                            return false;
                        };
                        if !pd.answers_named_key(key.as_str()) {
                            return false;
                        }
                        self.dispatch.call_arg_sources
                            .as_ref()
                            .and_then(|sources| sources.get(idx))
                            .and_then(|name| name.as_ref())
                            .is_some_and(|encoded| encoded.contains('='))
                            || varref_from_value(a).is_some()
                            || varref_from_value(val).is_some()
                            || match val.view() {
                                // `:$x` forwarding a read-only parameter
                                // (`sub f(Str :$x!)`) carries that parameter's
                                // cell, flagged as a read-only binding alias:
                                // no writable lvalue, so the `is rw` candidate
                                // yields to its `is copy` sibling (PDF::COS
                                // `coerce`).
                                ValueView::ContainerRef(cell) => !matches!(
                                    cell.readonly_kind(),
                                    Some(
                                        crate::ast::ReadonlyKind::Alias
                                            | crate::ast::ReadonlyKind::Immutable
                                    )
                                ),
                                ValueView::HashEntryRef { .. } | ValueView::Proxy { .. } => true,
                                _ => false,
                            }
                    });
                    if !writable {
                        return Ok(false);
                    }
                }

                // An unsupplied optional named param binds its type object, which
                // is `:U` (undefined). A `:D` (definite) smiley therefore fails to
                // bind unless a default supplies a defined value — so the candidate
                // does NOT match a call that omits it. Without this, `f(Int:D
                // :$size)` wrongly matched `f()` and out-dispatched the narrower
                // `f()` / `multi submethod BUILD()` candidate.
                if arg_val.is_none()
                    && pd.default.is_none()
                    && let Some(constraint) = &pd.type_constraint
                    && matches!(
                        crate::runtime::types::strip_type_smiley(constraint).1,
                        Some(":D")
                    )
                {
                    return Ok(false);
                }
                // Likewise its implicit default (the nominal type object, a
                // subset's refinee) must satisfy a subset constraint: rakudo's
                // trial bind fails, so the dispatcher falls through to the next
                // candidate instead of dying at bind time (#22950). The
                // positional form is checked where omitted positionals bind.
                if arg_val.is_none()
                    && pd.default.is_none()
                    && !pd.sigil_carrying_name().starts_with(['@', '%', '&'])
                    && pd.type_constraint.is_some()
                {
                    let value = self.omitted_optional_param_value(pd);
                    if self.check_omitted_optional_value(pd, &value).is_err() {
                        return Ok(false);
                    }
                }

                // A default its subset type refuses makes the candidate
                // inapplicable too, as for a positional.
                if arg_val.is_none()
                    && let Some(default_expr) = &pd.default
                    && self.matches_default_against_subset(pd)
                {
                    self.bind_earlier_named_params(
                        param_defs,
                        pd,
                        &named_args,
                        candidate_package,
                        &mut defaults,
                    );
                    let default = self.match_param_default(
                        pd,
                        default_expr,
                        candidate_package,
                        &mut defaults,
                    );
                    if let Ok(default) = default
                        && !default.is_nil()
                        && self.checked_default_param_value(pd, default).is_err()
                    {
                        return Ok(false);
                    }
                }

                // A named `::T` capture binds before a later parameter's `T`
                // is checked, as a positional one does (#21757).
                if let Some(captured_name) = pd.captured_type_name()
                    && let Some(ref val) = arg_val
                {
                    self.bind_type_capture(captured_name, val);
                }
                // Check type constraint on named param
                if let Some(constraint) = &pd.type_constraint
                    && let Some(ref val) = arg_val
                {
                    let resolved_constraint = self.resolved_param_constraint(pd, constraint);
                    // An aliased named parameter (`Str :f(:@foo)`) carries the
                    // sigil on the alias, as for the sigil checks below
                    // (Getopt::Long's `Str :fooo(:f(:@foo))`).
                    let sigil_name = pd.sigil_carrying_name();
                    if sigil_name.starts_with('@') || sigil_name.starts_with('%') {
                        // The constraint on a named aggregate param applies to
                        // the ELEMENTS (`Str:D :@alpha` binds an array of
                        // defined Strs), same as the positional branch above.
                        if !self.typed_container_param_matches(
                            sigil_name,
                            &resolved_constraint,
                            val,
                            None,
                            None,
                        ) && self
                            .typed_container_param_expected(sigil_name, &resolved_constraint)
                            .is_some()
                        {
                            return Ok(false);
                        }
                    } else if !self.type_matches_value_checked(&resolved_constraint, val)? {
                        return Ok(false);
                    }
                }

                // A named array/hash/code param can only bind a Positional/
                // Associative/Callable argument. Without this, `:@specification!
                // (Optionality $o, Version $v)` matched a single enum value and
                // out-dispatched the `Optionality :$specification!` candidate
                // (META6's trait pair), then died binding the destructure; and
                // `:&marshalled-by!` claimed a plain string and out-dispatched
                // the sibling `Str:D :$marshalled-by!` candidate (JSON::Marshal's
                // attribute traits, #8121). The `&` sigil constrains a named
                // parameter to Callable exactly as it does a positional one.
                if let Some(ref val) = arg_val {
                    // An aliased named parameter (`:c(:&cb)`) carries the sigil
                    // on the alias; the outer parameter is named for its
                    // external key `c` and has none.
                    let sigil_name = pd.sigil_carrying_name();
                    if sigil_name.starts_with('@') && !self.binds_to_positional_param(val) {
                        return Ok(false);
                    }
                    if sigil_name.starts_with('%') && !self.type_matches_value("Associative", val) {
                        return Ok(false);
                    }
                    if sigil_name.starts_with('&') && !self.type_matches_value("Callable", val) {
                        return Ok(false);
                    }
                    // Implicit Any constraint, as for a positional: an untyped
                    // `$` named parameter does not take a `Mu` type object, so a
                    // sibling `Mu :$type!` candidate is the one that applies.
                    if pd.type_constraint.is_none()
                        && !sigil_name.starts_with(['@', '%', '&'])
                        && !pd.slurpy
                        && !self.type_matches_value("Any", val)
                    {
                        return Ok(false);
                    }
                }

                // Check where constraint on named param. When the named arg is
                // absent, the constraint is still evaluated against the value the
                // parameter would bind to (its default, or the type-object
                // fallback for an optional named), matching Raku: a candidate
                // `:version($) where .so` must not match a no-`version` call, since
                // the topic is then the `Bool` type object and `.so` is False.
                if let Some(where_expr) = &pd.where_constraint {
                    let val = match &arg_val {
                        Some(v) => v.clone(),
                        None => {
                            if let Some(default_expr) = &pd.default {
                                // The default may read an earlier named param
                                // (`:$style = 'x', :$corners where C = W{$style}`):
                                // bind those first, as the real binder does.
                                self.bind_earlier_named_params(
                                    param_defs,
                                    pd,
                                    &named_args,
                                    candidate_package,
                                    &mut defaults,
                                );
                                match self.match_param_default(
                                    pd,
                                    default_expr,
                                    candidate_package,
                                    &mut defaults,
                                ) {
                                    Ok(v) => v,
                                    Err(_) => return Ok(false),
                                }
                            } else {
                                crate::runtime::types::missing_optional_param_value(pd)
                            }
                        }
                    };
                    let val = value_where_sees(pd, val);
                    let saved = self.env.clone();
                    self.install_match_context_for_where(&pd.name, &val);
                    // Bind every sibling named parameter supplied in this call so a
                    // `where` constraint on this param can reference the others, e.g.
                    // `:$line!, :$col! where $line == *`. Positional params get this
                    // for free (each is bound into env before later where-checks);
                    // named params are only reached here, so bind them explicitly.
                    for sib in param_defs.iter().filter(|s| s.named && !s.name.is_empty()) {
                        let sib_bare = sib
                            .name
                            .trim_start_matches(|c: char| "$@%&".contains(c))
                            .trim_start_matches(['!', '.']);
                        if let Some((_, v)) = named_args.iter().find(|(k, _)| k == sib_bare) {
                            self.env.insert(sib.name.clone(), v.clone());
                        }
                    }
                    self.env.insert_sym(crate::symbol::wk::topic(), val.clone());
                    // Bind the parameter name so `where {$param ...}` can reference
                    // it during dispatch matching (mirrors the positional path).
                    if !pd.name.is_empty() {
                        self.env.insert(pd.storage_name().into_owned(), val.clone());
                    }
                    // A renamed named parameter (`:op(@case) where @case[0] eq
                    // 'case'`) binds the value to its inner variable; the
                    // `where` reads that name, so bind it for the match too.
                    if pd.named_alias
                        && let Some([inner]) = pd.sub_signature.as_deref()
                        && !inner.name.is_empty()
                        && !inner.named
                        && inner.sub_signature.is_none()
                    {
                        self.env.insert(inner.storage_name().into_owned(), val.clone());
                    }
                    let ok = match where_expr.as_ref() {
                        Expr::AnonSub { .. } => {
                            let ev =
                                self.eval_param_where_in_candidate_package(pd, candidate_package);
                            self.where_truthy(ev)
                        }
                        Expr::MethodCall { target, .. } if matches!(target.as_ref(), Expr::Var(name) if name == "_") =>
                        {
                            let ev =
                                self.eval_param_where_in_candidate_package(pd, candidate_package);
                            self.where_truthy(ev)
                        }
                        _ => {
                            let ev =
                                self.eval_param_where_in_candidate_package(pd, candidate_package);
                            self.where_smartmatch(&val, ev)
                        }
                    };
                    // Keep the where clause's dynamic-variable side effects
                    // across the bindings rollback (A01-limits/misc.t).
                    self.restore_env_preserving_dynamics(saved);
                    if !ok? {
                        return Ok(false);
                    }
                }

                // Only a value its `where` accepted is taken apart.
                // A named parameter's sub-signature (`:$x! (Str $a, $b?)`)
                // unpacks the supplied value, so a value that does not unpack
                // to it makes the candidate inapplicable (a bare Str does not).
                //
                // An absent named parameter unpacks the value it would bind to
                // (its type object, when it has no default), so a sub-signature
                // that needs a positional makes a call without that name
                // inapplicable: `multi f(:literal($) ($payload, *@rest)) {...}`
                // does not match `f(:op(1))`, and so cannot out-rank a sibling
                // `:op(@) (...)` candidate (SQL::Abstract, #16612).
                if let Some(sub_params) = &pd.sub_signature {
                    if let Some(ref val) = arg_val {
                        if !super::signature::named_param_parens_accept(self, pd, sub_params, val)? {
                            return Ok(false);
                        }
                    } else if pd.default.is_none()
                        // `:a($u)` / `:a(@u)` only renames the variable; the
                        // one-parameter "sub-signature" is not an unpack.
                        && !pd.named_alias
                        && !sub_signature_binds_nothing(sub_params)
                    {
                        return Ok(false);
                    }
                }

                // The trailing sub-signature (`:q(@)! (% (:keyw!), $m)`) unpacks
                // the same value; one that does not fit makes the candidate
                // inapplicable instead of failing its bind later.
                if let Some(outer) = &pd.outer_sub_signature {
                    if let Some(ref val) = arg_val {
                        if !sub_signature_matches_value(self, outer, val)? {
                            return Ok(false);
                        }
                    } else if pd.default.is_none() && !sub_signature_binds_nothing(outer) {
                        return Ok(false);
                    }
                }
            }
            // A hash-slurpy (`*%v where {...}`) is invisible to the named-param
            // loop above (`pd.named` is false for it, mirroring the binder's
            // own `is_hash_slurpy` branch), so its own `where` clause was never
            // consulted during candidate matching -- such a candidate matched
            // unconditionally and either won over a candidate that should have
            // been tried instead, or (once the binder enforces the same
            // constraint) died binding the very call it was wrongly selected
            // for. Found via App::ShowPath's `License::SPDX`, whose
            // `multi method new(*%v where { not $_.keys })` zero-args-only
            // candidate matched every call.
            for pd in param_defs
                .iter()
                .filter(|pd| pd.slurpy && pd.name.starts_with('%'))
            {
                let Some(where_expr) = &pd.where_constraint else {
                    continue;
                };
                let mut hash_items = ValueMap::default();
                for arg in args {
                    let arg = unwrap_varref_value(arg.clone());
                    if let ValueView::Pair(key, v) = arg.view() {
                        let consumed = param_defs
                            .iter()
                            .any(|other| other.answers_named_key(key.as_str()));
                        if !consumed {
                            hash_items.insert(key.clone(), v.clone());
                        }
                    }
                }
                let slurpy_value = Value::hash_bare_values(hash_items);
                let saved = self.env.clone();
                self.install_match_context_for_where(&pd.name, &slurpy_value);
                self.env
                    .insert_sym(crate::symbol::wk::topic(), slurpy_value.clone());
                if !pd.name.is_empty() {
                    self.env.insert(pd.storage_name().into_owned(), slurpy_value.clone());
                }
                let ok = match where_expr.as_ref() {
                    Expr::AnonSub { .. } => {
                        let ev = self.eval_param_where_in_candidate_package(pd, candidate_package);
                        self.where_truthy(ev)
                    }
                    Expr::MethodCall { target, .. } if matches!(target.as_ref(), Expr::Var(name) if name == "_") =>
                    {
                        let ev = self.eval_param_where_in_candidate_package(pd, candidate_package);
                        self.where_truthy(ev)
                    }
                    _ => {
                        let ev = self.eval_param_where_in_candidate_package(pd, candidate_package);
                        self.where_smartmatch(&slurpy_value, ev)
                    }
                };
                self.restore_env_preserving_dynamics(saved);
                if !ok? {
                    return Ok(false);
                }
            }
            Ok(true)
        })();
        if matches!(result, Ok(true)) {
            self.publish_match_defaults(defaults);
        }
        if param_defs.iter().any(|pd| pd.where_constraint.is_some()) {
            // Keep where clauses' dynamic-variable side effects across the
            // bindings rollback (A01-limits/misc.t).
            self.restore_env_preserving_dynamics(saved_env);
        } else {
            self.env = saved_env;
        }
        result
    }

    /// Whether a native constraint is applicable during multi dispatch.  The
    /// value itself is boxed by the time this matcher runs, so provenance must
    /// come from the source VarRef metadata; a literal is always boxed.
    pub(crate) fn native_dispatch_arg_matches(
        &self,
        constraint: &str,
        args: &[Value],
        arg_idx: Option<usize>,
        site: &CallSite,
    ) -> bool {
        let base = crate::runtime::dispatch::constraint_base_name(constraint);
        if crate::runtime::native_types::native_family(base).is_none() {
            return true;
        }
        // Rakudo passes a literal beside a native argument of a two-argument
        // call as that native type: `multi f(int, int); f 42, my int $y`
        // works, while `f 42, 7`, `f $boxed, my int $y`, `f 42, my num $y` and
        // a three-argument call with one native do not.
        if args.len() == 2
            && let Some(idx) = arg_idx.filter(|idx| *idx < 2)
            && crate::opcode::marks_literal(site.literal_native_args, idx)
            && !args[idx].is_big_int()
            && self.native_arg_fits(constraint, args, Some(1 - idx), site)
        {
            return true;
        }
        self.native_arg_fits(constraint, args, arg_idx, site)
    }

    /// Whether the call site passed a native value of no variable
    /// (`$u + 1`) at `position`.
    // Cost: O(n), n = native arguments of the call.
    pub(crate) fn arg_is_native_value(&self, position: usize) -> bool {
        self.dispatch.call_arg_sources.as_ref().is_some_and(|sources| {
            sources.native_type(position).is_some()
                && sources.get(position).is_some_and(Option::is_none)
        })
    }

    /// Whether the argument at `arg_idx` is a native value that fits a
    /// parameter of the type `constraint`; true for a type that is not native.
    // Cost: O(1) plus the source variable's constraint lookup.
    pub(crate) fn native_arg_fits(
        &self,
        constraint: &str,
        args: &[Value],
        arg_idx: Option<usize>,
        site: &CallSite,
    ) -> bool {
        let family = crate::runtime::native_types::native_family(crate::runtime::dispatch::constraint_base_name(constraint));
        if family.is_none() {
            return true;
        }
        // The families do not mix: a `my int` argument fits neither a `uint`
        // nor a `num` parameter.
        match self.native_source_type(args, arg_idx) {
            Some(source) => crate::runtime::native_types::native_family(&source) == family,
            // The mark of an argument of no known type says whether it is
            // unsigned.
            None => {
                let unsigned = arg_idx.is_some_and(|idx| {
                    crate::opcode::marks_unsigned_native(site.literal_native_args, idx)
                });
                (family == Some("uint")) == unsigned
                    && self.native_source_arg(args, arg_idx, site)
            }
        }
    }

    /// Whether the argument at `arg_idx` is a native source: a container with
    /// a native cell, a variable declared `int` / `num` / `str`, or an
    /// anonymous native declaration the call site marked.
    // Cost: O(1) plus the source variable's constraint lookup.
    fn native_source_arg(&self, args: &[Value], arg_idx: Option<usize>, site: &CallSite) -> bool {
        // The call site marks a genuinely native argument (a declared native
        // variable or anonymous declaration) in the low half of the mask. A
        // literal is in the high half and is a boxed value (rakudo 2026.09,
        // #13065): `multi n(byte $a)` does not accept `n(1)` ("will never
        // work"), and beside a boxed candidate the boxed one wins.
        self.native_source_type(args, arg_idx).is_some()
            || arg_idx.is_some_and(|idx| idx < 16 && site.literal_native_args & (1 << idx) != 0)
    }

    /// The native type the argument at `arg_idx` was declared with, when its
    /// source is a native cell or variable.
    // Cost: O(1) plus the source variable's constraint lookup.
    pub(crate) fn native_source_type(&self, args: &[Value], arg_idx: Option<usize>) -> Option<String> {
        // A container argument whose cell is native (a `my byte` variable's
        // cell reached through a List item, ADR-15309) is a native source just
        // as a `VarRef` to that variable is.
        if let Some(native) = arg_idx
            .and_then(|idx| args.get(idx))
            .and_then(|arg| arg.native_container_type())
        {
            return Some(native);
        }

        if let Some(native) = arg_idx.and_then(|idx| {
            self.dispatch
                .call_arg_sources
                .as_ref()
                .and_then(|sources| sources.native_type(idx))
        }) {
            return Some(native.as_str().to_string());
        }

        let source_name = arg_idx
            .and_then(|idx| args.get(idx))
            .and_then(varref_from_value)
            .map(|(name, _)| name)
            .or_else(|| {
                arg_idx.and_then(|idx| {
                    self.dispatch.call_arg_sources
                        .as_ref()
                        .and_then(|sources| sources.get(idx))
                        .and_then(|name| name.as_ref())
                        .cloned()
                })
            });
        let source_varref = arg_idx
            .and_then(|idx| args.get(idx))
            .filter(|arg| arg.is_varref());
        if let Some(source_name) = source_name {
            let source_constraint = match source_varref {
                Some(varref) => varref
                    .as_varref()
                    .and_then(|(name, _, _)| self.varref_type_constraint(varref, name)),
                None => self.var_type_constraint(&source_name).or_else(|| {
                    self.var_type_constraint(source_name.trim_start_matches(['$', '@', '%', '&']))
                }),
            };
            if let Some(source) = source_constraint {
                let base = crate::runtime::dispatch::constraint_base_name(&source);
                if crate::runtime::native_types::native_family(base).is_some() {
                    return Some(base.to_string());
                }
            }
        }
        // `$y is rw` bound to a native variable: a reference to it, whose
        // native type only its cell knows.
        source_varref.and_then(|arg| self.native_reference_type(arg))
    }

    /// The native type of the variable that the parameter behind the `VarRef`
    /// `arg` refers to, when the parameter holds such a reference.
    // Cost: O(1), plus an env probe for a variable without a slot.
    fn native_reference_type(&self, arg: &Value) -> Option<String> {
        let (name, value, None) = arg.as_varref()? else {
            return None;
        };
        if let Some(native) = value.native_container_type() {
            return Some(native);
        }
        // The `VarRef` holds the value read through the cell; the cell is in
        // the slot of the frame that makes the call, or in the env.
        let code = if self.current_code == 0 {
            None
        } else {
            // SAFETY: `current_code` is the address of the live bytecode frame
            // the VM is running, as at its other readers.
            Some(unsafe { &*(self.current_code as *const crate::opcode::CompiledCode) })
        };
        let in_slot = arg.varref_slot().and_then(|slot| {
            let slot = slot as usize;
            (code?.locals.get(slot)?.as_str() == name.as_str())
                .then(|| self.locals.get(slot)?.native_container_type())?
        });
        in_slot.or_else(|| self.env.get_sym(name)?.native_container_type())
    }

    /// Whether the argument at `idx` is a native variable, which has no
    /// Scalar. An `is rw` parameter bound to one is none: it holds a
    /// reference that a raw parameter takes over (#25797).
    // Cost: as `native_source_type`.
    pub(crate) fn is_native_variable_source(&self, args: &[Value], idx: usize) -> bool {
        match args.get(idx) {
            Some(arg) if arg.is_varref() => self.is_native_variable_arg(arg),
            _ => self.native_source_type(args, Some(idx)).is_some(),
        }
    }

    /// [`Self::resolved_type_capture_name`] for a parameter's constraint, except
    /// that a type-only parameter naming an enum value (`multi m(Store)`) keeps
    /// its bare spelling even when a package short-name alias (`Store` for a
    /// module's `Pkg::Store` class) would otherwise capture it.
    // Cost: O(1) lookups.
    pub(crate) fn resolved_param_constraint(&self, pd: &ParamDef, constraint: &str) -> String {
        if self.type_only_enum_value_shadows_alias(pd, constraint) {
            return constraint.to_string();
        }
        self.written_param_constraint(pd, constraint)
            .unwrap_or_else(|| self.resolved_type_capture_name(constraint))
    }

    /// `constraint` of `pd` spelled as the type it names where the signature
    /// is written, when a lexical type of the spelling exists somewhere: the
    /// frame checking the argument may see a caller's `my class C`, which is
    /// another type (#23111). `None` leaves the name to the run-time lookup.
    // Cost: O(1) when the program declares no lexical type of the spelling;
    // else a few registry probes.
    pub(crate) fn written_param_constraint(&self, pd: &ParamDef, constraint: &str) -> Option<String> {
        use crate::param_code::ParamCode;
        self.written_type_spelling(pd.code.written_type()?, constraint)
    }

    /// `constraint` spelled as the class or role `registered`, which it names
    /// where it is written; see [`Self::written_param_constraint`].
    // Cost: as `written_param_constraint`.
    pub(crate) fn written_type_spelling(&self, registered: &str, constraint: &str) -> Option<String> {
        // `Array[C]` is recorded whole, its lexical types by their registered
        // names, only when it names one (`Compiler::note_written_param_types`).
        if registered.contains('[') {
            return Some(registered.to_string());
        }
        let (base, smiley) = strip_type_smiley(constraint);
        // A `my` type of a package is indexed under its qualified name.
        let of_package = registered.contains('\u{0}') && crate::qualified::is_qualified_str(registered);
        // `P::I` of a caller is another type when it has a lexical `P` (#24689).
        let hideable = match crate::qualified::split_first(crate::qualified::known_symbol(base)) {
            Some((head, _)) => {
                crate::symbol::may_have_lexical_storage(crate::qualified::known_symbol(head))
            }
            // Asked of the registry too, whose generation the callers that
            // cache this answer key it by.
            None => {
                crate::symbol::may_have_lexical_storage(crate::qualified::known_symbol(base))
                    && self.types.registry().has_lexical_type_key_for(base)
            }
        };
        if (!of_package && !hideable)
            || !self.has_type_direct(registered)
            || (crate::runtime::types::any_type_capture_seen()
                && self.has_type_capture_binding(base))
            // A type of the running package is the nearer declaration, which
            // the compiler does not record. An import is none, next to the
            // `my` type that the compiler did record, nor is the package's own
            // type that this `my` type hides (`MM::E` behind `MM::E\0<id>`).
            || self.package_type_alias(base).is_some_and(|alias| {
                !registered.contains('\u{0}')
                    || registered.split_once('\u{0}').is_some_and(|(hidden, _)| hidden != alias)
                        && crate::qualified::package_parent(Symbol::intern(&alias)).is_some_and(
                        |owner| {
                            crate::qualified::package_ancestors(self.current_package_sym())
                                .any(|package| package == owner)
                        },
                    )
            })
        {
            return None;
        }
        let smiley = smiley.unwrap_or("");
        if registered.contains('\u{0}') {
            return Some(format!("{registered}{smiley}"));
        }
        self.resolve_type_in_current_package(base)
            .is_none_or(|own| own == registered)
            .then(|| format!("CORE::{registered}{smiley}"))
    }

    /// [`Self::resolved_param_constraint`] that borrows `constraint` when
    /// nothing resolves it (the common `Point $other` / `Int $n` case), so a
    /// typed parameter's bind does not allocate a `String` per call.
    // Cost: O(1) lookups.
    pub(crate) fn resolved_param_constraint_cow<'a>(
        &self,
        pd: &ParamDef,
        constraint: &'a str,
    ) -> std::borrow::Cow<'a, str> {
        if self.type_only_enum_value_shadows_alias(pd, constraint) {
            return std::borrow::Cow::Borrowed(constraint);
        }
        match self
            .written_param_constraint(pd, constraint)
            .or_else(|| self.try_resolved_type_capture_name(constraint))
        {
            Some(resolved) => std::borrow::Cow::Owned(resolved),
            None => std::borrow::Cow::Borrowed(constraint),
        }
    }

    /// Whether `pd` is a type-only parameter whose bare name is an enum value
    /// and not a directly registered type.
    // Cost: O(1) lookups.
    pub(crate) fn type_only_enum_value_shadows_alias(
        &self,
        pd: &ParamDef,
        constraint: &str,
    ) -> bool {
        pd.is_type_only()
            && (self.written_param_enum_value(pd).is_some()
                || self.enum_bare_value(constraint).is_some())
            && !self.has_type_direct(constraint)
    }

    /// Whether `arg` satisfies a type-only parameter whose bare identifier is not
    /// a type: an enum value (`multi m(Store)`) or a `constant` bound to a value.
    /// Shared by multi dispatch and the fast method binder so both agree.
    // Cost: O(1) lookups plus one value comparison.
    pub(crate) fn type_only_param_value_matches(
        &mut self,
        pd: &ParamDef,
        resolved_constraint: &str,
        arg: &Value,
    ) -> bool {
        if let Some(expected_val) = self
            .written_param_enum_value(pd)
            .or_else(|| self.enum_bare_value(resolved_constraint))
        {
            if *arg != expected_val {
                return false;
            }
        } else if let Some(expected_val) = self.type_name_binding(resolved_constraint) {
            // A `constant` bound to a value (`multi f(G)`):
            // rakudo smartmatches the argument against it,
            // which for a definite object is `===` -- WHICH
            // identity, not structural equality, so a fresh
            // `Point.new(v => 1)` does not bind to `G` unless
            // `Point` gives itself value semantics.
            //
            // The constant's type is the parameter's NOMINAL
            // type, checked first as for any parameter: an
            // argument of another type can never bind, and
            // rakudo never asks either side for its `WHICH`.
            // Warming first ran secp256k1's user `WHICH` on
            // `G` -- two field inversions -- for every `Int *
            // Int` that reached `multi infix:<*>(Int $n where
            // ..., G)` (#9967).
            if let ValueView::Instance { class_name, .. } = expected_val.view()
                && !self.type_matches_value(class_name.as_str(), arg)
            {
                return false;
            }
            // An aggregate constant (`my constant Open = %( :op<(> )`,
            // `constant L = (1, 2)`) is no single object whose identity an
            // argument could share: the parameter smartmatches, which
            // `Map`/`List`.ACCEPTS answers by value (#14158).
            if matches!(
                expected_val.view(),
                ValueView::Hash(_) | ValueView::Array(..)
            ) {
                if !self.smart_match_values(arg, &expected_val) {
                    return false;
                }
                return true;
            }
            self.warm_which_identity_for_identity(arg);
            self.warm_which_identity_for_identity(&expected_val);
            if !crate::runtime::values_identical(arg, &expected_val) {
                return false;
            }
        } else if !self.type_matches_value(resolved_constraint, arg) {
            return false;
        }
        true
    }

    pub(crate) fn method_args_match(&mut self, args: &[Value], param_defs: &[ParamDef]) -> Result<bool, RuntimeError> {
        let is_invocant_param =
            |p: &ParamDef| p.is_invocant;
        let all_invocant_only = param_defs.iter().all(is_invocant_param);
        if all_invocant_only {
            // Hot path for methods like `method m { ... }` where only the implicit invocant
            // is present in signature metadata. Reject any explicit user arguments quickly.
            for arg in args {
                match arg.view() {
                    ValueView::Pair(key, _) if key == TEST_CALLSITE_LINE_KEY => {}
                    ValueView::ValuePair(key, _) => {
                        if let ValueView::Str(name) = key.view() {
                            if name.as_str() != TEST_CALLSITE_LINE_KEY {
                                return Ok(false);
                            }
                        } else {
                            return Ok(false);
                        }
                    }
                    _ => return Ok(false),
                }
            }
            return self.args_match_param_types(args, &[]);
        }

        let filtered_storage;
        let filtered_params: &[ParamDef] = if param_defs.iter().any(is_invocant_param) {
            filtered_storage = param_defs
                .iter()
                .filter(|p| !is_invocant_param(p))
                .cloned()
                .collect::<Vec<_>>();
            filtered_storage.as_slice()
        } else {
            // Common path: method signatures without explicit invocant metadata.
            param_defs
        };
        let positional_params: Vec<&ParamDef> =
            filtered_params.iter().filter(|p| !p.named).collect();
        let positional_arg_count = args
            .iter()
            .filter(|arg| !arg.is_string_pair_value())
            .count();
        let mut required = 0usize;
        let mut has_positional_slurpy = false;
        let mut has_hash_slurpy = false;
        for pd in &positional_params {
            if pd.is_variadic() {
                if pd.sigilless {
                    // Capture parameter (|c) absorbs both positional and named args
                    has_positional_slurpy = true;
                    has_hash_slurpy = true;
                } else if pd.name.starts_with('%') {
                    has_hash_slurpy = true;
                } else {
                    has_positional_slurpy = true;
                }
            } else if pd.default.is_none() && !pd.optional_marker {
                required += 1;
            }
        }
        let max_positional = positional_params
            .iter()
            .filter(|p| !p.is_variadic())
            .count();
        if has_positional_slurpy {
            if positional_arg_count < required {
                return Ok(false);
            }
        } else if positional_arg_count < required || positional_arg_count > max_positional {
            return Ok(false);
        }
        if !has_hash_slurpy {
            // `answers_named_key` covers every alias a named parameter
            // answers to (`:s(:$sort)` accepts both `:s(...)` and
            // `:sort(...)`), not just its primary sigil-stripped name — a
            // multi-alias named param (`:leaves(:rays(:$n))`, Graph::Star's
            // own constructor) otherwise never matched a call spelled with
            // any alias but the first, silently losing the dispatch to a
            // less-specific ancestor candidate whose implicit `*%_` slurpy
            // swallowed the "unrecognized" named arg instead.
            for arg in args {
                if let ValueView::Pair(key, _) = arg.view()
                    && key != TEST_CALLSITE_LINE_KEY
                    && !filtered_params
                        .iter()
                        .any(|p| p.named && p.answers_named_key(key.as_str()))
                {
                    return Ok(false);
                }
                if let ValueView::ValuePair(key, _) = arg.view()
                    && let ValueView::Str(name) = key.view()
                    && name.as_str() != TEST_CALLSITE_LINE_KEY
                    && !filtered_params
                        .iter()
                        .any(|p| p.named && p.answers_named_key(name.as_str()))
                {
                    return Ok(false);
                }
            }
        }
        self.args_match_param_types(args, filtered_params)
    }

    /// Create an error for calling a sub with empty signature `()` with arguments.
    pub(crate) fn reject_args_for_empty_sig(args: &[Value]) -> RuntimeError {
        // The positionals come first: `f(:a, 1)` has one too many. A `ValuePair`
        // is a positional pair (parenthesized), not a named argument.
        let passed = args
            .iter()
            .filter(|a| !matches!(a.view(), ValueView::Pair(..)))
            .count();
        let named = args.iter().find_map(|a| match a.view() {
            ValueView::Pair(key, _) if key != TEST_CALLSITE_LINE_KEY => Some(key.clone()),
            _ => None,
        });
        match named {
            Some(name) if passed == 0 => {
                RuntimeError::new(format!("Unexpected named argument '{name}' passed"))
            }
            _ => RuntimeError::new(super::arity_message::too_many_positionals(0, 0, passed)),
        }
    }
}

/// A `where` evaluation that did not return a value: an exception escapes
/// the dispatch, a control-flow signal is a non-match.
fn where_failure(e: RuntimeError) -> Result<bool, RuntimeError> {
    if e.control.is_none() { Err(e) } else { Ok(false) }
}


/// Whether a RakuAST node `arg` satisfies the RakuAST parameter type `tc`
/// (`RakuAST::Node:D`, `RakuAST::IntLiteral`), answered from rakudo's
/// measured hierarchy ([`crate::rakuast::type_object_does`]) -- the same
/// last step the general matcher takes for such a value -- without the
/// matcher's earlier layers (~15k instructions per check;
/// `RakuAST::Deparse` asks it for each of its 267 `multi method deparse`
/// candidates). A node is always definite, so `:D` holds; `:U`/`:_`, a
/// parameterization or a coercion, a type object and any non-RakuAST
/// type answer `None` and take the general path unchanged.
// Cost: O(d + r), d = MRO depth, r = roles of the node's class.
fn rakuast_node_accepts(tc: &str, arg: &Value) -> Option<bool> {
    let ValueView::RakuAst(node) = arg.view() else {
        return None;
    };
    let base = tc.strip_suffix(":D").unwrap_or(tc);
    if !base.starts_with("RakuAST::") {
        return None;
    }
    // Only `::` separators: a `:U`/`:_` smiley leaves an odd colon, a
    // parameterization, coercion or sub-signature a bracket.
    let mut colons = 0usize;
    for b in base.bytes() {
        match b {
            b':' => colons += 1,
            b'[' | b']' | b'(' | b')' | b'<' | b'>' | b'{' | b' ' => return None,
            _ => {}
        }
    }
    if !colons.is_multiple_of(2) {
        return None;
    }
    Some(crate::rakuast::type_object_does(node.class.printed_name(), base))
}

/// Whether a sub-signature can unpack "nothing": every parameter is optional,
/// defaulted or slurpy. A named parameter that is absent from a call unpacks
/// no value, so one whose sub-signature needs an element
/// (`:literal($) ($payload, *@rest)`) makes the candidate inapplicable, as in
/// rakudo.
// Cost: O(p), p = the sub-signature's parameters.
fn sub_signature_binds_nothing(sub_params: &[ParamDef]) -> bool {
    sub_params
        .iter()
        .all(|p| p.slurpy || p.default.is_some() || p.optional_marker || (p.named && !p.required))
}

impl crate::runtime::dispatch_state::DispatchState {
    /// Verify that every `is rw` positional parameter in a subsignature is
    /// matched by a writable variable argument.  `args` is the full positional
    /// argument list of the enclosing call and `start` is the index of the
    /// first argument consumed by the capture carrying this subsignature.
    /// Positional (non-Pair) args are mapped to positional subsignature params
    /// in order; an `is rw` param requires a VarRef or a known argument source.
    fn sub_signature_rw_args_writable(
        &self,
        sub_params: &[ParamDef],
        args: &[Value],
        start: usize,
    ) -> bool {
        let mut arg_idx = start;
        for pd in sub_params {
            if pd.named || pd.slurpy {
                continue;
            }
            // Advance to the next positional (non-Pair) argument.
            while arg_idx < args.len()
                && matches!(
                    unwrap_varref_value(args[arg_idx].clone()).view(),
                    ValueView::Pair(..) | ValueView::ValuePair(..)
                )
            {
                arg_idx += 1;
            }
            if arg_idx >= args.len() {
                break;
            }
            if pd.traits.iter().any(|t| t == "rw") {
                let raw_arg = args.get(arg_idx);
                let is_varref = raw_arg
                    .map(|a| varref_from_value(a).is_some())
                    .unwrap_or(false);
                let has_arg_source = self.call_arg_sources
                    .as_ref()
                    .and_then(|sources| sources.get(arg_idx))
                    .and_then(|name| name.as_ref())
                    .is_some();
                // A `Proxy` (an `is rw` method's result) is itself a writable lvalue.
                let is_proxy = raw_arg
                    .map(|a| unwrap_varref_value(a.clone()).is_proxy_value())
                    .unwrap_or(false);
                if !is_varref && !has_arg_source && !is_proxy {
                    return false;
                }
            }
            arg_idx += 1;
        }
        true
    }
}

impl crate::runtime::type_state::TypeState {
    /// Whether `param_defs` cannot take `args` by SHAPE alone -- the positional
    /// arity, a required named parameter nobody supplied, a named argument no
    /// parameter consumes -- so the candidate can be refused before its scope
    /// is entered and before the matcher allocates its working vectors and
    /// snapshots the env. Each test is the one `args_match_param_types_inner`
    /// makes (same counting of variadics, captures and `%`-slurpies); it only
    /// moves them first. A refusal there happens before any argument value is
    /// looked at, so nothing is skipped that could have run user code, except
    /// for the named-argument tests, which in the matcher follow the positional
    /// type checks: those are applied only when no `subset` exists and no
    /// parameter carries a `where` or a sub-signature, i.e. when the checks
    /// they would have followed cannot run user code.
    // Cost: O(p + a * p), p = parameters of the candidate, a = arguments.
    fn candidate_shape_excludes(&self, args: &[Value], param_defs: &[ParamDef]) -> bool {
        if param_defs.is_empty() {
            return false;
        }
        let mut required = 0usize;
        let mut max_positional = 0usize;
        let mut variadic = false;
        for pd in param_defs {
            if pd.named || (pd.slurpy && pd.name.starts_with('%')) {
                continue;
            }
            if pd.is_variadic()
                || pd.name == "_capture"
                || (pd.slurpy && pd.sigilless)
                || pd.is_capture_subsignature()
            {
                variadic = true;
                continue;
            }
            max_positional += 1;
            if pd.default.is_none() && !pd.optional_marker {
                required += 1;
            }
        }
        let positional = args
            .iter()
            .filter(|arg| !arg.unwrap_varref().is_string_pair_value())
            .count();
        if positional < required || (!variadic && positional > max_positional) {
            return true;
        }
        if !self.registry().subsets.is_empty()
            || param_defs.iter().any(|pd| {
                pd.where_constraint.is_some()
                    || pd.code_signature.is_some()
                    || (pd.sub_signature.is_some() && !pd.named_alias)
            })
        {
            return false;
        }
        let has_named_slurpy = param_defs.iter().any(|pd| {
            pd.is_capture_subsignature() || (pd.slurpy && (pd.name.starts_with('%') || (pd.sigilless && !pd.onearg)))
        });
        if !has_named_slurpy {
            for arg in args {
                let arg = arg.unwrap_varref();
                if let ValueView::Pair(key, _) = arg.view() {
                    let consumed = param_defs.iter().any(|pd| {
                        if pd.named {
                            pd.answers_named_key(key)
                        } else {
                            pd.name.strip_prefix(':') == Some(key.as_str())
                        }
                    });
                    if !consumed {
                        return true;
                    }
                }
            }
        }
        for pd in param_defs.iter().filter(|pd| pd.named) {
            if pd.required && pd.default.is_none() {
                let supplied = args.iter().any(|a| {
                    let a = a.unwrap_varref();
                    a.is_string_pair_value()
                        && matches!(a.view(), ValueView::Pair(key, _) if pd.answers_named_key(key))
                });
                if !supplied {
                    return true;
                }
            }
        }
        false
    }
}
