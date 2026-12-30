use super::*;
use super::main_capture::{ParsedMainArgs, param_all_names};
use crate::ast::FunctionDef;
use crate::opcode::CompiledFns;

/// Which `MAIN` candidates take the arguments, and what the call did.
pub(super) enum MainDispatch {
    /// A candidate accepted the arguments and its body ran to completion.
    Called,
    /// No candidate's signature accepts the arguments.
    NoMatch,
}

impl Interpreter {
    /// Rakudo's "Potential difficulties" worry for an `is rw` parameter on
    /// any MAIN candidate, emitted once whichever dispatch path runs.
    pub(super) fn warn_rw_main_params(&mut self, candidates: &[FunctionDef]) {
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

    /// Whether any `MAIN` of the program is inside its `unit module NS;` (or
    /// `unit package`): rakudo calls the one of the outermost scope only, which
    /// is declared or imported ahead of that statement.
    // Cost: O(s) up to that statement, s = top-level statements.
    pub(super) fn unit_package_holds_main(&self, mainline: &[Stmt]) -> bool {
        let unit = |stmt: &Stmt| matches!(stmt, Stmt::Package { is_unit: true, .. });
        let Some(at) = mainline.iter().position(unit) else {
            return false;
        };
        let main = crate::sym!("MAIN");
        !mainline[..at].iter().any(|stmt| match stmt {
            Stmt::SubDecl { name, .. } | Stmt::ProtoDecl { name, .. } => *name == main,
            Stmt::VarDecl { name, .. } => name == "&MAIN",
            Stmt::Use { module, .. } => self.module_exports_main(module),
            _ => false,
        })
    }

    /// Whether the loaded `module` exports a `MAIN`.
    // Cost: O(1) expected.
    fn module_exports_main(&self, module: &str) -> bool {
        let exported = self.module.world.exported_subs.read();
        exported
            .get(module)
            .is_some_and(|names| names.contains_key("MAIN"))
            || self.parse_time_hook_exports_main(module)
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

    /// Rakudo's implicit `MAIN` handling is `RUN-MAIN(&MAIN, ...)`.
    fn dispatch_main_inner(
        &mut self,
        _compiled_fns: &CompiledFns,
    ) -> Result<(), RuntimeError> {
        let no_routine = self.collect_main_candidates().is_empty();
        // A module's `proto MAIN` that was not imported is left without its
        // candidates, which went when the module was loaded. It is no `MAIN`
        // of the program.
        if no_routine {
            self.types
                .drop_foreign_global_main_proto(self.io.program_path_sym);
        }
        let main = self.resolve_code_var("MAIN");
        // `constant &MAIN = sub { ... }` and `my &MAIN = ...` are a `MAIN` too.
        if no_routine && !matches!(main.deref_container().view(), ValueView::Sub(_)) {
            return Ok(());
        }
        let main = if no_routine { main.deref_container() } else { main };
        // A program's own `RUN-MAIN` takes the place of the core one.
        if let Some(own) = self.own_routine_value("RUN-MAIN") {
            let mut args = vec![main, Value::NIL];
            if !crate::parser::current_language_version_starts_with("6.c") {
                args.push(Value::pair("in-as-argsfiles".to_string(), Value::TRUE));
            }
            return self.vm_call_on_value(own, args, None).map(|_| ());
        }
        self.run_main(main, Value::NIL)
    }

    /// Call the routine `name`, or the code value that stands for it, with
    /// `parsed`, if one of its `candidates` accepts them. When none does, the values of options given once are
    /// tried as one-element lists, for the array parameters (`:@files`) that
    /// a single `--files=x` is meant for.
    // Cost: O(c * p) plus the `where` clauses and the call, c = candidates,
    // p = parameters each; times 2^o in a failed first try, o = the options
    // given once that a candidate takes as a list.
    pub(super) fn dispatch_main_args(
        &mut self,
        (name, code): (&str, Option<&Value>),
        candidates: &[FunctionDef],
        parsed: &ParsedMainArgs,
    ) -> Result<MainDispatch, RuntimeError> {
        let mut accepted = self.main_candidates_accepting(candidates, parsed)?;
        let mut parsed = std::borrow::Cow::Borrowed(parsed);
        if accepted.is_empty() {
            let listable: Vec<usize> = (0..parsed.named.len())
                .filter(|&i| {
                    let (option, value) = &parsed.named[i];
                    !matches!(value.view(), ValueView::Array(..))
                        && self.option_takes_list(option, candidates)
                })
                .collect();
            for chosen in combinations(&listable) {
                let mut tried = parsed.clone().into_owned();
                for i in chosen {
                    let value = &mut tried.named[i].1;
                    *value = Value::array(vec![value.clone()]);
                }
                accepted = self.main_candidates_accepting(candidates, &tried)?;
                if !accepted.is_empty() {
                    parsed = std::borrow::Cow::Owned(tried);
                    break;
                }
            }
        }
        let Some(first) = accepted.first() else {
            return Ok(MainDispatch::NoMatch);
        };
        let args = parsed.call_args();
        // A `proto MAIN` with a body of its own (`{ $config = ...; {*} }`)
        // runs it first, as rakudo's `RUN-MAIN` calls `&MAIN` itself: run the
        // proto through the VM (it closes over its module's lexicals), and its
        // `{*}` dispatches to the candidate.
        let proto_result = match code {
            Some(_) => None,
            None => self.vm_try_run_nontrivial_proto_body(
                name,
                args.clone(),
                &CompiledFns::default(),
                &crate::runtime::call_site::CallSite::none(),
            ),
        };
        let result = match (proto_result, code) {
            (Some(result), _) => result,
            (None, Some(code)) => self.vm_call_on_value(code.clone(), args, None),
            (None, None) if accepted.len() == 1 => self.call_routine_def(first, args),
            // Which of them is the closest is the multi dispatcher's to say.
            (None, None) => self.call_function(name, args),
        };
        // rakudo's `RUN-MAIN` SINKS whatever `MAIN` returns
        // (`roast/S06-other/main.t`'s "MAIN return value is sunk"): a `map` in
        // its tail runs, and an unhandled `Failure` or an unsuccessful `Proc`
        // ends the program.
        let answer = match result {
            Ok(answer) => Some(answer),
            Err(e) if e.return_value.is_some() => e.return_value,
            Err(e) if e.message.is_empty() => None,
            Err(e) => return Err(e),
        };
        if let Some(answer) = answer {
            self.sink_callback_value(&answer)?;
        }
        Ok(MainDispatch::Called)
    }

    /// The `candidates` whose signature binds the arguments and that expect
    /// every option given.
    // Cost: O(c * p) plus the `where` clauses, c = candidates, p = parameters.
    fn main_candidates_accepting<'c>(
        &mut self,
        candidates: &'c [FunctionDef],
        parsed: &ParsedMainArgs,
    ) -> Result<Vec<&'c FunctionDef>, RuntimeError> {
        let args = parsed.call_args();
        let mut accepted = Vec::new();
        for candidate in candidates {
            if options_fit(candidate, parsed)
                && self.args_match_param_types_in_scope(&args, candidate)?
            {
                accepted.push(candidate);
            }
        }
        Ok(accepted)
    }

    /// Whether some candidate has a parameter for `option` that binds a list.
    fn option_takes_list(&mut self, option: &str, candidates: &[FunctionDef]) -> bool {
        let list = Value::array(Vec::new());
        candidates
            .iter()
            .flat_map(|c| c.param_defs.iter())
            .filter(|pd| pd.named && !pd.slurpy)
            .any(|pd| {
                (pd.name.starts_with('@')
                    || pd
                        .type_constraint
                        .as_deref()
                        .is_some_and(|tc| self.type_matches_value(tc, &list)))
                    && param_all_names(pd).iter().any(|n| n == option)
            })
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
            .sort_by_key(|x| std::cmp::Reverse(candidate_specificity(x)));
        candidates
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

/// Whether `candidate` has every option it requires among `parsed`, and
/// takes every option in it.
fn options_fit(candidate: &FunctionDef, parsed: &ParsedMainArgs) -> bool {
    let mut takes_any = false;
    let mut names = Vec::new();
    for pd in candidate.param_defs.iter() {
        // A `|capture` or `*%rest` collects the options nobody else takes.
        // Neither is flagged `named`, so they are told by their shape.
        // `+a` and `**@a` collect arguments.
        takes_any |= !pd.onearg
            && !pd.name.starts_with('@')
            && (pd.double_slurpy
                || pd.slurpy && (pd.named || pd.name.starts_with('%') || !pd.name.starts_with(['$', '@', '*'])));
        if pd.named && !pd.slurpy {
            let own = param_all_names(pd);
            if pd.required
                && pd.default.is_none()
                && !pd.optional_marker
                && !parsed.named.iter().any(|(n, _)| own.contains(n))
            {
                return false;
            }
            names.extend(own);
        }
    }
    takes_any || parsed.named.iter().all(|(n, _)| names.contains(n))
}

/// Every non-empty combination of `items`, the smaller ones first. Past
/// `MAX_COMBINED` items the later ones are left out: rakudo tries them all,
/// which no command line survives.
// Cost: O(2^n * n) in the length of `items`, n <= `MAX_COMBINED`.
fn combinations(items: &[usize]) -> Vec<Vec<usize>> {
    const MAX_COMBINED: usize = 12;
    let items = &items[..items.len().min(MAX_COMBINED)];
    let mut sets: Vec<Vec<usize>> = (1u32..1 << items.len())
        .map(|set| {
            items
                .iter()
                .enumerate()
                .filter(|(i, _)| set >> i & 1 == 1)
                .map(|(_, item)| *item)
                .collect()
        })
        .collect();
    sets.sort_by_key(Vec::len);
    sets
}
