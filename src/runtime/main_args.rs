use super::*;
use crate::ast::{FunctionDef, ParamDef};
use crate::opcode::CompiledFns;

pub(super) struct ParsedMainArgs {
    pub(super) positional: Vec<Value>,
    pub(super) named: Vec<(String, Value)>,
}

/// Outcome of attempting to dispatch one MAIN candidate against a fixed set of
/// parsed arguments (see [`Interpreter::try_dispatch_candidate`]).
pub(super) enum CandidateDispatch {
    /// The candidate accepted the args and its body ran to completion.
    Called,
    /// The candidate's signature does not accept these args — try the next one.
    NoMatch,
    /// The candidate matched but its body raised a real error — propagate it.
    Error(RuntimeError),
}

pub(super) struct NamedParamInfo {
    names: Vec<String>,
    is_bool: bool,
    requires_value: bool,
    is_array: bool,
}

#[derive(Default)]
pub(super) struct SubMainOpts {
    pub(super) named_anywhere: bool,
    bundling: bool,
    allow_no: bool,
    coerce_allomorphs_to: Option<String>,
    numeric_suffix_as_value: bool,
}

impl Interpreter {
    pub(super) fn read_sub_main_opts(&self) -> SubMainOpts {
        let mut opts = SubMainOpts::default();
        let hash = self
            .env
            .get("%*SUB-MAIN-OPTS")
            .cloned()
            .unwrap_or(Value::NIL);
        let items = match hash.view() {
            ValueView::Hash(h) => h.clone(),
            _ => return opts,
        };
        for (key, value) in items.iter() {
            match key.as_str() {
                "named-anywhere" => opts.named_anywhere = value.truthy(),
                "bundling" => opts.bundling = value.truthy(),
                "allow-no" => opts.allow_no = value.truthy(),
                "coerce-allomorphs-to" => {
                    let name = match value.view() {
                        ValueView::Package(n) => n.resolve().to_string(),
                        _ => value.to_string_value(),
                    };
                    opts.coerce_allomorphs_to = Some(name);
                }
                "numeric-suffix-as-value" => {
                    opts.numeric_suffix_as_value = value.truthy();
                }
                _ => {}
            }
        }
        opts
    }

    /// Rakudo's "Potential difficulties" worry for an `is rw` parameter on
    /// any MAIN candidate, emitted once whichever dispatch path runs.
    fn warn_rw_main_params(&mut self, candidates: &[FunctionDef]) {
        if candidates.iter().any(|c| {
            c.param_defs
                .iter()
                .any(|pd| pd.traits.iter().any(|t| t == "rw"))
        }) {
            self.emit_stderr(
                "Potential difficulties:\n    \
                 'is rw' on parameters of 'sub MAIN' usually cannot \
                 be satisfied.\n    \
                 Did you mean 'is copy'?\n",
            );
        }
    }

    /// Run `MAIN`. From language version 6.d on, `$*ARGFILES` is `$*IN` for
    /// the duration of the call: the mainline has already read the files named
    /// on the command line (`lines` / `get` at file scope), and `MAIN` receives
    /// them as arguments, so a read inside it is a read of standard input.
    // Cost: O(1) plus the MAIN call.
    pub(super) fn dispatch_main(
        &mut self,
        compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let swap = !crate::parser::current_language_version_starts_with("6.c");
        let saved: Vec<(&str, Option<Value>)> = if swap {
            let stdin = self.get_dynamic_handle("$*IN");
            ["$*ARGFILES", "*ARGFILES"]
                .into_iter()
                .map(|key| {
                    let old = self.env.get(key).cloned();
                    if let Some(stdin) = &stdin {
                        self.env.insert(key.to_string(), stdin.clone());
                    }
                    (key, old)
                })
                .collect()
        } else {
            Vec::new()
        };
        let result = self.dispatch_main_inner(compiled_fns);
        for (key, old) in saved {
            if let Some(old) = old {
                self.env.insert(key.to_string(), old);
            }
        }
        result
    }

    fn dispatch_main_inner(
        &mut self,
        _compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let all_candidates = self.collect_main_candidates();
        if all_candidates.is_empty() {
            return Ok(());
        }
        // Rakudo's implicit MAIN handling *is* `RUN-MAIN(&MAIN, ...)`, which
        // builds the dispatch capture with an `ARGS-TO-CAPTURE` (and reports a
        // failed dispatch with a `GENERATE-USAGE`) found in scope — a module
        // exporting one (Getopt::Long, re-exported by App::Lorea) replaces the
        // default command-line parser. Take the same path when either is
        // present; the plain parser below is the no-hook case.
        if self.resolve_function("ARGS-TO-CAPTURE").is_some()
            || self.resolve_function("GENERATE-USAGE").is_some()
        {
            self.warn_rw_main_params(&all_candidates);
            let main = self.resolve_code_var("MAIN");
            self.builtin_run_main(&[main, Value::NIL])?;
            return Ok(());
        }
        let main_def = all_candidates[0].clone();
        let sub_main_opts = self.read_sub_main_opts();

        let args_val = self
            .env
            .get("@*ARGS")
            .cloned()
            .unwrap_or_else(|| Value::array(Vec::new()));
        let raw_args: Vec<String> = if let Some((items, ..)) = args_val.into_array() {
            items.iter().map(|v| v.to_string_value()).collect()
        } else {
            Vec::new()
        };

        let package = self.current_package();
        let usage_candidates = self.usage_candidates(&package, "MAIN", Some(&main_def));
        let usage = self.generate_usage(&usage_candidates, None);
        self.set_usage_var(&usage);

        self.warn_rw_main_params(&all_candidates);

        for candidate in &all_candidates {
            let named_info = Self::extract_named_param_info(candidate);
            let parsed = match Self::parse_cli_args(&raw_args, &named_info, &sub_main_opts) {
                Ok(parsed) => parsed,
                Err(_) => continue,
            };
            match self.try_dispatch_candidate(candidate, &parsed, &sub_main_opts) {
                CandidateDispatch::Called => return Ok(()),
                CandidateDispatch::NoMatch => continue,
                CandidateDispatch::Error(e) => return Err(e),
            }
        }

        self.handle_main_dispatch_failure(&usage_candidates, &all_candidates, &raw_args)?;
        Ok(())
    }

    /// Check whether a single MAIN candidate accepts the already-parsed
    /// positional/named args and, if so, call it. Shared by the automatic MAIN
    /// dispatch (`dispatch_main`, parsing `@*ARGS`) and the user-facing
    /// `RUN-MAIN` (parsing a `Capture`). `parsed` is the fixed argument set for
    /// this attempt; the per-candidate signature shape decides acceptance.
    pub(super) fn try_dispatch_candidate(
        &mut self,
        candidate: &FunctionDef,
        parsed: &ParsedMainArgs,
        sub_main_opts: &SubMainOpts,
    ) -> CandidateDispatch {
        let named_info = Self::extract_named_param_info(candidate);
        let has_capture = candidate.param_defs.iter().any(|p| {
            p.slurpy && !p.named && !p.double_slurpy && !p.name.starts_with(['$', '@', '%', '*'])
        });
        let has_slurpy_named = has_capture
            || candidate.param_defs.iter().any(|p| {
                // A `*%rest` hash slurpy collects leftover named args; it carries
                // a `%` sigil but is not itself flagged `named`, so match on the
                // sigil too — otherwise a MAIN taking only `*%_` would reject any
                // named CLI arg as unexpected.
                p.double_slurpy || (p.named && p.slurpy) || (p.slurpy && p.name.starts_with('%'))
            });
        let has_slurpy_positional = candidate
            .param_defs
            .iter()
            .any(|p| p.slurpy && !p.named && !p.double_slurpy);

        let positional_params: Vec<&ParamDef> = candidate
            .param_defs
            .iter()
            .filter(|p| !p.named && !p.slurpy && !p.double_slurpy)
            .collect();
        let required_positional = positional_params
            .iter()
            .filter(|p| p.default.is_none() && !p.optional_marker)
            .count();
        let max_positional = if has_slurpy_positional {
            usize::MAX
        } else {
            positional_params.len()
        };
        if parsed.positional.len() < required_positional || parsed.positional.len() > max_positional
        {
            return CandidateDispatch::NoMatch;
        }
        // A literal positional constraint (e.g. `multi MAIN('info', ...)`)
        // must match the corresponding argument by value -- otherwise a
        // literal candidate would greedily match any call of the same
        // arity, dropping the literal arg into the slurpy of the wrong
        // command. The CLI string is coerced to the param's type before
        // comparison so numeric literals (`MAIN(42, ...)`) match too.
        for (idx, pd) in positional_params.iter().enumerate() {
            if let Some(lit) = &pd.literal_value {
                match parsed.positional.get(idx) {
                    Some(arg) => {
                        let coerced = self.coerce_cli_arg(arg, pd);
                        if coerced != *lit && coerced.to_string_value() != lit.to_string_value() {
                            return CandidateDispatch::NoMatch;
                        }
                    }
                    None => return CandidateDispatch::NoMatch,
                }
            }
        }
        for pd in candidate.param_defs.iter() {
            if pd.named && pd.required && pd.default.is_none() && !pd.optional_marker {
                let param_names = Self::param_all_names(pd);
                if !parsed.named.iter().any(|(n, _)| param_names.contains(n)) {
                    return CandidateDispatch::NoMatch;
                }
            }
        }
        if !has_slurpy_named {
            let all_accepted: Vec<String> =
                named_info.iter().flat_map(|ni| ni.names.clone()).collect();
            if parsed.named.iter().any(|(n, _)| !all_accepted.contains(n)) {
                return CandidateDispatch::NoMatch;
            }
        }
        match self.call_main_with_parsed_args(candidate, parsed, sub_main_opts) {
            Ok(()) => CandidateDispatch::Called,
            Err(e) => {
                // Fall through to the next candidate ONLY when argument binding
                // was rejected (a parameter type / `where` constraint mismatch
                // or an arity mismatch) — i.e. this candidate does not accept
                // these args. An error raised from the *body* of a matched
                // candidate must propagate, not be masked as a dispatch failure.
                if Self::is_main_binding_rejection(&e) {
                    CandidateDispatch::NoMatch
                } else {
                    CandidateDispatch::Error(e)
                }
            }
        }
    }

    pub(super) fn collect_main_candidates(&self) -> Vec<FunctionDef> {
        self.collect_cli_candidates("MAIN")
    }

    /// The candidates of the command-line handler `name` (`MAIN`, or the
    /// routine handed to `RUN-MAIN`), most specific first; candidates of equal
    /// specificity keep their declaration order.
    pub(super) fn collect_cli_candidates(&self, name: &str) -> Vec<FunctionDef> {
        let mut candidates: Vec<FunctionDef> = Vec::new();
        let mut seen_keys = std::collections::HashSet::new();
        let name_sym = Symbol::intern(name);
        let prefixes: Vec<String> = {
            let multi_prefix = |pkg: &str| {
                let key = crate::qualified::qualified(Symbol::intern(pkg), name_sym);
                format!("{}/", key.as_str())
            };
            let mut p = vec![multi_prefix("GLOBAL")];
            let pkg = self.current_package();
            if !crate::qualified::is_global_name(&pkg) {
                p.push(multi_prefix(&pkg));
            }
            p
        };
        let mut rows: Vec<_> = self
            .types.routines()
            .functions
            .iter_materialized()
            .filter(|(key, _)| {
                let ks = key.resolve();
                prefixes.iter().any(|prefix| ks.starts_with(prefix))
            })
            .map(|(_, def)| def.clone())
            .collect();
        // Every candidate has two registry rows (hoist pass and in-sequence
        // pass, see `routine_candidate_defs`); keep the declaration-order one.
        rows.sort_by_key(|def| def.decl_order);
        for def in rows {
            if seen_keys.insert(def.body_fingerprint()) {
                candidates.push((*def).clone());
            }
        }
        if candidates.is_empty()
            && let Some(def) = self.resolve_function(name)
        {
            candidates.push((*def).clone());
        }
        candidates
            .sort_by(|a, b| Self::candidate_specificity(b).cmp(&Self::candidate_specificity(a)));
        candidates
    }

    fn candidate_specificity(def: &FunctionDef) -> i32 {
        let mut score = 0i32;
        for pd in def.param_defs.iter() {
            if let Some(tc) = &pd.type_constraint {
                match tc.as_str() {
                    "Any" | "Mu" => score += 1,
                    "Bool" => score += 2,
                    "Str" | "Int" | "Num" | "Rat" => score += 3,
                    _ => score += 4,
                }
            }
            if pd.named && pd.name.starts_with('@') {
                score -= 1;
            }
        }
        score
    }

    pub(super) fn extract_named_param_info(def: &FunctionDef) -> Vec<NamedParamInfo> {
        def.param_defs
            .iter()
            .filter(|pd| pd.named)
            .map(|pd| NamedParamInfo {
                names: Self::param_all_names(pd),
                is_bool: pd.type_constraint.as_ref().is_some_and(|t| t == "Bool"),
                requires_value: pd
                    .type_constraint
                    .as_ref()
                    .is_some_and(|t| t != "Bool" && t != "Any"),
                is_array: pd.name.starts_with('@'),
            })
            .collect()
    }

    fn param_all_names(pd: &ParamDef) -> Vec<String> {
        // A named alias chain (`:x(:y(:$zed))`) answers to every link.
        let sig = crate::value::signature::param_def_to_sig_param(pd);
        if !sig.named_names.is_empty() {
            return sig.named_names;
        }
        let mut names = vec![pd.name.trim_start_matches(['$', '@', '%']).to_string()];
        if let Some(sub_params) = &pd.sub_signature {
            for sp in sub_params {
                let alias = sp.name.trim_start_matches(['$', '@', '%']);
                if !alias.is_empty() && !names.contains(&alias.to_string()) {
                    names.push(alias.to_string());
                }
            }
        }
        names
    }

    /// One `MAIN` argument as it arrives from the command line.
    ///
    /// Rakudo runs every command-line argument through `val()` before binding
    /// it (`Rakudo::Internals::PROCESS-ARGS`), so a numeric-looking argument
    /// reaches `MAIN` as the matching allomorph — `42` is an `IntStr`, `3.5` a
    /// `RatStr`, `1e3` a `NumStr` — and anything else stays a plain `Str`.
    /// That is what makes `sub MAIN($x) { say $x.^name }` print `IntStr`, and
    /// what lets an untyped parameter be used as both a number and a string.
    /// Applies to positional arguments and to named-option *values*; a bare
    /// flag (`--verbose`, `--/verbose`, `--no-verbose`) is a `Bool`, not text,
    /// and is unaffected.
    fn cli_value(arg: &str) -> Value {
        crate::runtime::builtins_collection::builtin_val(&[Value::str(arg.to_string())])
    }

    pub(super) fn parse_cli_args(
        raw_args: &[String],
        named_info: &[NamedParamInfo],
        opts: &SubMainOpts,
    ) -> Result<ParsedMainArgs, String> {
        let mut positional = Vec::new();
        let mut named: Vec<(String, Value)> = Vec::new();
        let mut i = 0;
        let mut positional_started = false;
        // `--` ends option parsing outright: what follows is positional even
        // with `:named-anywhere`, which only lets options follow ordinary
        // positionals (`red migration apply --test -- raku -e 'exit 0'`,
        // #18479).
        let mut options_ended = false;

        while i < raw_args.len() {
            let arg = &raw_args[i];

            // The first `--` is the terminator wherever it stands, also after
            // a positional; a later one is an ordinary positional word.
            if arg == "--" && !options_ended {
                positional_started = true;
                options_ended = true;
                i += 1;
                continue;
            }
            if options_ended || (positional_started && !opts.named_anywhere) {
                positional.push(Self::cli_value(arg));
                i += 1;
                continue;
            }
            if arg == "--" {
                positional_started = true;
                options_ended = true;
                i += 1;
                continue;
            }
            if let Some(rest) = arg.strip_prefix("--/") {
                named.push((rest.to_string(), Value::FALSE));
                i += 1;
                continue;
            }
            if opts.allow_no
                && let Some(rest) = arg.strip_prefix("--no-")
                && !rest.is_empty()
            {
                named.push((rest.to_string(), Value::FALSE));
                i += 1;
                continue;
            }
            if let Some(rest) = arg.strip_prefix("--") {
                if rest.is_empty() {
                    i += 1;
                    continue;
                }
                if let Some(eq_pos) = rest.find('=') {
                    let key = &rest[..eq_pos];
                    let val = &rest[eq_pos + 1..];
                    let info = named_info
                        .iter()
                        .find(|ni| ni.names.iter().any(|n| n == key));
                    if let Some(ni) = info
                        && ni.is_array
                    {
                        if let Some(existing) = named.iter_mut().find(|(n, _)| n == key) {
                            let old = std::mem::replace(&mut existing.1, Value::NIL);
                            if let Some((items, ..)) = old.into_array() {
                                let mut v: Vec<Value> = items.to_vec();
                                v.push(Self::cli_value(val));
                                existing.1 = Value::array(v);
                            }
                        } else {
                            named.push((key.to_string(), Value::array(vec![Self::cli_value(val)])));
                        }
                        i += 1;
                        continue;
                    }
                    named.push((key.to_string(), Self::cli_value(val)));
                    i += 1;
                    continue;
                }
                let key = rest;
                let info = named_info
                    .iter()
                    .find(|ni| ni.names.iter().any(|n| n == key));
                if let Some(ni) = info {
                    if ni.is_bool {
                        named.push((key.to_string(), Value::TRUE));
                        i += 1;
                        continue;
                    }
                    if ni.requires_value && i + 1 < raw_args.len() {
                        named.push((key.to_string(), Self::cli_value(&raw_args[i + 1])));
                        i += 2;
                        continue;
                    }
                }
                named.push((key.to_string(), Value::TRUE));
                i += 1;
                continue;
            }
            if arg.starts_with('-') && arg.len() > 1 && !arg.starts_with("--") {
                let rest = &arg[1..];
                if let Some(eq_pos) = rest.find('=') {
                    let key = &rest[..eq_pos];
                    let val = &rest[eq_pos + 1..];
                    named.push((key.to_string(), Self::cli_value(val)));
                    i += 1;
                    continue;
                }
                if opts.numeric_suffix_as_value && rest.len() >= 2 {
                    let first_char = rest.chars().next().unwrap();
                    let suffix = &rest[first_char.len_utf8()..];
                    if first_char.is_ascii_alphabetic()
                        && suffix.chars().all(|c| c.is_ascii_digit())
                    {
                        let int_val: i64 = suffix.parse().unwrap_or(0);
                        let mut mixins = ValueMap::default();
                        mixins.insert("Str".to_string(), Value::str(suffix.to_string()));
                        named.push((
                            first_char.to_string(),
                            Value::mixin(Value::int(int_val), mixins),
                        ));
                        i += 1;
                        continue;
                    }
                }
                if opts.bundling && rest.len() >= 2 && rest.chars().all(|c| c.is_ascii_alphabetic())
                {
                    for ch in rest.chars() {
                        named.push((ch.to_string(), Value::TRUE));
                    }
                    i += 1;
                    continue;
                }
                let key = rest;
                let info = named_info
                    .iter()
                    .find(|ni| ni.names.iter().any(|n| n == key));
                if let Some(ni) = info {
                    if ni.is_bool {
                        named.push((key.to_string(), Value::TRUE));
                        i += 1;
                        continue;
                    }
                    if ni.requires_value && i + 1 < raw_args.len() {
                        named.push((key.to_string(), Self::cli_value(&raw_args[i + 1])));
                        i += 2;
                        continue;
                    }
                }
                named.push((key.to_string(), Value::TRUE));
                i += 1;
                continue;
            }
            positional.push(Self::cli_value(arg));
            positional_started = true;
            i += 1;
        }
        Ok(ParsedMainArgs { positional, named })
    }

    /// Whether a `MAIN` candidate call error represents *argument binding
    /// rejection* (so multi-dispatch should try the next candidate) rather than
    /// an error thrown from a matched candidate's body (which must propagate).
    ///
    /// Discriminated by exception class, not a substring match: a parameter type
    /// / `where` constraint failure is `X::TypeCheck::Argument` /
    /// `X::TypeCheck::Binding::*`, and an arity mismatch carries a "Too
    /// few/many positionals passed" message. Body errors such as
    /// `X::TypeCheck::Return` or `X::Hash::Store::OddNumber` are excluded.
    fn is_main_binding_rejection(e: &RuntimeError) -> bool {
        if e.message.contains("Too few positionals passed")
            || e.message.contains("Too many positionals passed")
        {
            return true;
        }
        if let Some(ex) = e.exception.as_ref()
            && let ValueView::Instance { class_name, .. } = ex.as_ref().view()
        {
            let name = class_name.resolve();
            return name == "X::TypeCheck::Argument" || name.starts_with("X::TypeCheck::Binding");
        }
        false
    }

    fn call_main_with_parsed_args(
        &mut self,
        candidate: &FunctionDef,
        parsed: &ParsedMainArgs,
        opts: &SubMainOpts,
    ) -> Result<(), RuntimeError> {
        let positional_params: Vec<&ParamDef> = candidate
            .param_defs
            .iter()
            .filter(|p| !p.named && !p.slurpy && !p.double_slurpy)
            .collect();
        let mut args = Vec::new();
        for (i, arg) in parsed.positional.iter().enumerate() {
            let mut coerced = if let Some(pd) = positional_params.get(i) {
                self.coerce_cli_arg(arg, pd)
            } else {
                // Beyond the declared positionals (e.g. into a slurpy `*@a`):
                // untyped, so apply enum auto-conversion like an untyped param.
                self.autoconvert_cli_enum_value(arg)
            };
            if let Some(ref target_type) = opts.coerce_allomorphs_to {
                coerced = Self::coerce_to_type(&coerced, target_type);
            }
            args.push(coerced);
        }
        // Build a lookup from accepted named-arg names to their parameter so that
        // CLI string values can be coerced (e.g. to an enum) before binding.
        let named_params: Vec<&ParamDef> =
            candidate.param_defs.iter().filter(|p| p.named).collect();
        for (name, value) in &parsed.named {
            let coerced = named_params
                .iter()
                .find(|pd| Self::param_all_names(pd).iter().any(|n| n == name))
                .map(|pd| self.coerce_cli_arg(value, pd))
                .unwrap_or_else(|| value.clone());
            // Rakudo takes these values from a hash, so a Boolean is a
            // container and a captured `|c` shows `:foo(Bool::True)`, not `:foo`.
            args.push(Value::pair(name.clone(), coerced.itemize_for_hash_element()));
        }
        // A `proto MAIN` with a body of its own (`{ $config = ...; {*} }`)
        // runs it first, as rakudo's `RUN-MAIN` calls `&MAIN` itself: run the
        // proto through the VM (it closes over its module's lexicals), and its
        // `{*}` dispatches to the candidate.
        let name = candidate.name.resolve();
        let result = match self.vm_try_run_nontrivial_proto_body(
            &name,
            args.clone(),
            &CompiledFns::default(),
            &crate::runtime::call_site::CallSite::none(),
        ) {
            Some(result) => result,
            None => self.call_routine_def(candidate, args),
        };
        // rakudo's `RUN-MAIN` SINKS whatever `MAIN` returns
        // (`roast/S06-other/main.t`'s "MAIN return value is sunk"), so a `MAIN`
        // whose tail is a `map` still runs its callback. Since ADR-0058 that
        // tail is a not-yet-run Seq rather than an already-evaluated List, and
        // dropping it here dropped the side effects with it.
        match result {
            Ok(v) => {
                self.sink_map_grep_seq(&v)?;
                Ok(())
            }
            Err(e) if e.return_value.is_some() => {
                if let Some(v) = e.return_value {
                    self.sink_map_grep_seq(&v)?;
                }
                Ok(())
            }
            Err(e) if e.message.is_empty() => Ok(()),
            Err(e) => Err(e),
        }
    }

    /// Report a failed implicit `MAIN` dispatch the way Rakudo's `RUN-MAIN`
    /// does: an old-style `USAGE` sub if one is in scope, else the generated
    /// usage (narrowed to the sub-command the first argument names) on
    /// `$*OUT` with exit code 0 for `--help`, on `$*ERR` with 2 otherwise.
    fn handle_main_dispatch_failure(
        &mut self,
        usage_candidates: &[super::main_usage::UsageCandidate],
        main_candidates: &[FunctionDef],
        raw_args: &[String],
    ) -> Result<(), RuntimeError> {
        let named_info: Vec<NamedParamInfo> = main_candidates
            .iter()
            .flat_map(Self::extract_named_param_info)
            .collect();
        let sub_main_opts = self.read_sub_main_opts();
        let parsed = Self::parse_cli_args(raw_args, &named_info, &sub_main_opts).ok();
        let help_requested = parsed
            .as_ref()
            .is_some_and(|p| p.named.iter().any(|(k, v)| k == "help" && v.truthy()));
        if self.resolve_function("USAGE").is_some() {
            self.call_function("USAGE", vec![])?;
        } else {
            let first = parsed.as_ref().and_then(|p| p.positional.first());
            let usage = self.generate_usage(usage_candidates, first);
            if help_requested {
                self.io.emit_output(&format!("{usage}\n"));
            } else {
                self.emit_stderr(&format!("{usage}\n"));
            }
        }
        self.control.exit_code = if help_requested { 0 } else { 2 };
        Ok(())
    }

    /// Bind the read-only `$*USAGE` to the default usage message.
    pub(super) fn set_usage_var(&mut self, usage: &str) {
        self.env
            .insert("$*USAGE".to_string(), Value::str(usage.to_string()));
        self.env
            .insert("*USAGE".to_string(), Value::str(usage.to_string()));
        self.lexicals.mark_readonly("$*USAGE");
        self.lexicals.mark_readonly("*USAGE");
    }

    /// Auto-convert an untyped CLI argument string to an enum value when the
    /// string is an unambiguous value name of a known enum. Used for MAIN
    /// parameters without a type constraint (e.g. slurpy `*@a`).
    fn autoconvert_cli_enum_value(&mut self, arg: &Value) -> Value {
        let name = match arg.view() {
            ValueView::Str(s) => s.to_string(),
            _ => return arg.clone(),
        };
        // Bool is a core enum but is represented natively rather than in
        // `enum_types`; convert its value names directly.
        match name.as_str() {
            "True" => return Value::TRUE,
            "False" => return Value::FALSE,
            _ => {}
        }
        let matching: Vec<String> = self
            .types.registry()
            .enum_types
            .iter()
            .filter(|(_, variants)| variants.iter().any(|(k, _)| k == &name))
            .map(|(enum_name, _)| enum_name.clone())
            .collect();
        if matching.len() == 1 {
            let variants = self.types.registry().enum_types.get(&matching[0]).cloned();
            if let Some(variants) = variants
                && let Some(enum_val) = Self::enum_variant_by_name(&matching[0], &variants, &name)
            {
                return enum_val;
            }
        }
        arg.clone()
    }

    fn coerce_cli_arg(&mut self, arg: &Value, pd: &ParamDef) -> Value {
        let tc = match &pd.type_constraint {
            Some(t) => t.as_str(),
            // Untyped parameters: Raku auto-converts a CLI argument that is an
            // unambiguous value name of a known enum (e.g. `True` -> Bool::True,
            // `Less` -> Order::Less). Leave the string unchanged otherwise.
            None => return self.autoconvert_cli_enum_value(arg),
        };
        let s = arg.to_string_value();
        match tc {
            "Int" => s
                .parse::<i64>()
                .map(Value::int)
                .unwrap_or_else(|_| arg.clone()),
            "Num" => s
                .parse::<f64>()
                .map(Value::num)
                .unwrap_or_else(|_| arg.clone()),
            "Rat" => s
                .parse::<f64>()
                .map(Value::num)
                .unwrap_or_else(|_| arg.clone()),
            _ => {
                // If the parameter is typed with an enum, coerce the CLI string to
                // the matching enum variant so type-checked binding succeeds. An
                // unmatched string is left unchanged so dispatch can reject it.
                let enum_key = self.resolve_enum_type_key(tc);
                let variants = enum_key
                    .as_deref()
                    .and_then(|key| self.types.registry().enum_types.get(key).cloned());
                if let (Some(key), Some(variants)) = (enum_key.as_deref(), variants)
                    && let Some(enum_val) = Self::enum_variant_by_name(key, &variants, &s)
                {
                    return enum_val;
                }
                // Subset-typed parameters keep the raw string; the subset's `where`
                // clause is validated during signature binding.
                arg.clone()
            }
        }
    }

    fn coerce_to_type(val: &Value, target: &str) -> Value {
        let s = val.to_string_value();
        match target {
            "Str" => Value::str(s),
            "Int" => s
                .parse::<i64>()
                .map(Value::int)
                .unwrap_or_else(|_| val.clone()),
            "Num" => s
                .parse::<f64>()
                .map(Value::num)
                .unwrap_or_else(|_| val.clone()),
            _ => val.clone(),
        }
    }
}
