//! Running Raku code from inside a regex/grammar match on the caller's own
//! interpreter.
//!
//! The regex engine reaches user code at several points besides the inline
//! `{ … }` / `<?{ … }>` atoms (which run through `eval_regex_inline_code`):
//! a `<{ … }>` interpolation, a `** { … }` quantifier, a subrule argument
//! expression, a parameterized `token t($x)` body, a regex value's signature
//! binding, a grammar method called as a subrule, a custom-HOW `find_method`,
//! and the in-parse action runs behind `$<x>.made`. Each of them used to build
//! a whole scratch `Interpreter` for the call — an interpreter construction, an
//! env clone and a registry copy per call — and run the code there (#10151).
//!
//! They now run on `self`, inside [`Interpreter::run_regex_sub_eval`]. What
//! the scratch gave them was isolation: every write the code made to its env
//! was dropped with the scratch. The helper keeps exactly that contract on the
//! running interpreter by swapping the env out and back — `Env` is a
//! copy-on-write `Arc`, so both swaps are O(1) — together with the few other
//! pieces of per-evaluation state a fresh interpreter started empty (the
//! compiled-local writeback log, the readonly-name set). State
//! outside those (the registry, the IO handle table, the unit and package
//! lexical stores, the in-progress `:actions` object) is the caller's own, which
//! the scratch could only approximate by copying it in.

use super::super::*;
use crate::env::Env;
use crate::symbol::Symbol;

impl Interpreter {
    /// Run `f` for a rule whose code runs in `package`. When that is not the
    /// running package, `package`'s own variables are bound meanwhile: the
    /// grammar inheriting or composing the rule may have some of the same
    /// names. A name the running rule binds itself (`frame_authoritative`,
    /// see [`Self::with_rule_lexicals`]) stays its own.
    // Cost: O(1) when `package` is current or has no variables; else O(s), s =
    // its variables; plus `f`.
    pub(in crate::runtime) fn with_declaring_body_statics<R>(
        &mut self,
        package: Symbol,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        if package == self.current_package_sym()
            || !(self.lexicals.class_has_package_lexicals(package.as_str())
                || self.is_composition_scope(package))
        {
            return f(self);
        }
        let mut shadowed: Vec<(Symbol, Option<Value>)> = Vec::new();
        let own = std::mem::take(&mut self.frame_authoritative);
        self.inject_class_body_statics_saving_except(package.as_str(), &mut shadowed, &own);
        self.frame_authoritative = own;
        let result = f(self);
        self.restore_class_body_statics(shadowed.into_iter());
        result
    }

    /// Run `f`, code of a rule declared in `declared` and called from `pkg`,
    /// in the package it was declared in: its free names are not looked up in
    /// a grammar that inherits the rule, or a class that composes it, with a
    /// variable or routine of its own of the same name.
    // Cost: as `with_regex_rule_package_context`.
    pub(in crate::runtime) fn in_rule_package<R>(
        &mut self,
        declared: Option<Symbol>,
        pkg: Symbol,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        self.with_regex_rule_package_context(declared, |interp| {
            let _package = declared
                .filter(|package| *package != pkg)
                .map(|package| interp.enter_package_guarded_sym(package));
            f(interp)
        })
    }

    /// Run `f`, a variable read of the rule `rule` called from `pkg`, over the
    /// variables of the package `declared` it was declared in; `None` when
    /// that is `pkg`, whose variables are bound already.
    // Cost: O(1) when `declared` is `None`, else as `with_rule_lexicals` plus
    // `with_declaring_body_statics`.
    pub(in crate::runtime) fn with_rule_variables<R>(
        &mut self,
        declared: Option<Symbol>,
        (rule, pkg): (Option<Symbol>, Symbol),
        caps: &RegexCaptures,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let Some(declared) = declared else {
            return f(self);
        };
        self.with_rule_lexicals(caps, rule, pkg, |interp| {
            interp.with_declaring_body_statics(declared, f)
        })
    }

    /// Run `f` for the rule `rule` called from `pkg`: the names the rule binds
    /// itself -- the `:my` lexicals of `caps` and its parameters -- are read
    /// ahead of a package's variable of the same name.
    // Cost: O(1) when no package has a variable to shadow; else O(v + p), v =
    // the lexicals, p = the parameters (a memo probe); plus `f`.
    pub(in crate::runtime) fn with_rule_lexicals<R>(
        &mut self,
        caps: &RegexCaptures,
        rule: Option<Symbol>,
        pkg: Symbol,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        if self.lexicals.package_lexicals.read().is_empty() {
            return f(self);
        }
        let params = rule.and_then(|rule| self.runtime_rule_params_sym(rule.as_str(), rule, pkg));
        let own = caps
            .regex_vars()
            .keys()
            .map(|name| Symbol::intern(name))
            .chain(
                params
                    .iter()
                    .flat_map(|names| names.iter())
                    .map(|name| Symbol::intern(name)),
            )
            .collect();
        let outer = std::mem::replace(&mut self.frame_authoritative, own);
        let result = f(self);
        self.frame_authoritative = outer;
        result
    }

    /// Stamp a named rule's declaration package on its match-time code while
    /// retaining the outer regex literal's captured context for its own code.
    /// The caller separately keeps the rule's dispatch package active; these
    /// differ for an inherited rule. `None` keeps the current stamp.
    ///
    /// Cost: O(p), p = the package name length, plus `f`.
    pub(in crate::runtime) fn with_regex_rule_package_context<R>(
        &mut self,
        pkg: Option<Symbol>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let Some(pkg) = pkg else {
            return f(self);
        };
        let package_key = Self::regex_package_key();
        let distribution_key = Self::regex_distribution_key();
        let routine_context_key = Self::regex_routine_context_key();
        let saved_package = self.env.get_sym(package_key).cloned();
        let saved_distribution = self.env.get_sym(distribution_key).cloned();
        let saved_routine_context = self.env.get_sym(routine_context_key).cloned();
        let own_names_key = Self::regex_own_names_key();
        let saved_own_names = self.env.get_sym(own_names_key).cloned();
        let distribution = self
            .module.resolve_package_distribution(pkg.as_str())
            .unwrap_or(Value::NIL);
        self.env.insert_sym(package_key, Value::str(pkg.resolve()));
        self.env.insert_sym(distribution_key, distribution);
        // Embedded code in a named regex belongs to that rule's declaration,
        // not to an outer literal that happened to call it. A regex body is
        // not a lexical Routine return boundary on Rakudo.
        self.env.insert_sym(routine_context_key, Value::FALSE);
        // Nor does it see the variables of the routine around that literal, but
        // those of the routine around the rule's declaration.
        let rule_names = super::regex_token_closure::any_rule_own_names()
            .then(|| self.env.get_sym(Self::rule_own_names_key()).cloned())
            .flatten();
        if rule_names.is_some() {
            self.env.insert_sym(Self::rule_own_names_key(), Value::str(String::new()));
        }
        let names_own = saved_own_names.is_some() || rule_names.is_some();
        if names_own {
            let names = rule_names.clone().unwrap_or_else(|| Value::str(String::new()));
            self.env.insert_sym(own_names_key, names);
        }
        let result = self.with_declaring_body_statics(pkg, f);
        match saved_package {
            Some(value) => self.env.insert_sym(package_key, value),
            None => self.env.remove_sym(package_key),
        };
        match saved_distribution {
            Some(value) => self.env.insert_sym(distribution_key, value),
            None => self.env.remove_sym(distribution_key),
        };
        match saved_routine_context {
            Some(value) => self.env.insert_sym(routine_context_key, value),
            None => self.env.remove_sym(routine_context_key),
        };
        if let Some(names) = rule_names {
            self.env.insert_sym(Self::rule_own_names_key(), names);
        }
        match saved_own_names {
            Some(names) => self.env.insert_sym(own_names_key, names),
            None if names_own => self.env.remove_sym(own_names_key),
            None => None
        };
        result
    }

    /// Run `f` on this interpreter with `env` as its env and, when `pkg` is
    /// given, `pkg` as the current package; restore both afterwards.
    ///
    /// The env writes `f` makes are discarded, as they were when this code ran
    /// in a scratch interpreter: a caller that wants one of them reads it out
    /// of `self.env` inside `f`. The compiled-local writeback log
    /// (`pending_local_updates`) and the inline-code-block flag are started
    /// empty and restored for the same reason — an entry logged against the
    /// swapped-in env must not be replayed into the caller's slots, and the
    /// caller's own pending entries must not be drained by `f`. So is the
    /// readonly-name set, which lives beside the env rather than in it: a
    /// parameter `f` binds (`token t(:$value)`) is marked readonly there, and
    /// left in place that mark made the caller's own same-named `$value`
    /// unassignable after the match.
    ///
    /// Cost: O(p), p = the captured package name length when one is present;
    /// otherwise O(1), plus `f`.
    pub(in crate::runtime) fn run_regex_sub_eval<R>(
        &mut self,
        mut env: Env,
        pkg: Option<Symbol>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        if let Some(package) = pkg
            && env.get_sym(Self::regex_package_key()).is_some()
        {
            // A named rule owns its own package even when called from code
            // embedded in a regex literal of another package.
            env.insert_sym(Self::regex_package_key(), Value::str(package.resolve()));
            env.insert_sym(
                Self::regex_distribution_key(),
                self.module.resolve_package_distribution(package.as_str())
                    .unwrap_or(Value::NIL),
            );
        }
        let pkg = pkg.or_else(|| {
            env.get_sym(Self::regex_package_key())
                .map(|value| Symbol::intern(&value.to_string_value()))
        });
        let _pkg_guard = pkg.map(|p| self.enter_package_guarded_sym(p));
        let saved_env = std::mem::replace(&mut self.env, env);
        let saved_pending = std::mem::take(&mut self.coherence.pending_local_updates);
        let saved_in_code_block =
            std::mem::replace(&mut self.regex_state.in_regex_code_block, false);
        let saved_readonly = self.lexicals.take_readonly_state();
        let saved_sub_eval = std::mem::replace(&mut self.regex_state.in_regex_sub_eval, true);
        let result = self.in_rule_code(f);
        self.regex_state.in_regex_sub_eval = saved_sub_eval;
        self.lexicals.restore_readonly_state(saved_readonly);
        self.regex_state.in_regex_code_block = saved_in_code_block;
        self.coherence.pending_local_updates = saved_pending;
        self.env = saved_env;
        result
    }

    /// [`Self::run_regex_sub_eval_here`] for a ROUTINE CALL the engine makes on
    /// the user's behalf (a grammar method reached as a subrule, a custom-HOW
    /// `find_method` and the wrapper it returns): the call keeps the env
    /// isolation, except that an assignment to a dynamic variable the caller
    /// already has reaches the caller, as it does from any method call
    /// (`method ws { $*HIGHWATER = self.pos; ... }`, #11326). A `my $*X`
    /// declared inside the call stays local: it is gone from the env once the
    /// routine returns, and a name the caller does not bind is never written.
    ///
    /// The call runs over a block tier ([`Self::open_block_env_tier`]), so the
    /// writes to replay are read back from the tier's own overlay rather than
    /// diffed against the whole visible env.
    ///
    /// Cost: O(w), w = names the call wrote by name (O(v) over the visible env
    /// when the call replaced the env wholesale), plus `f`.
    pub(in crate::runtime) fn run_regex_sub_call_here<R>(
        &mut self,
        pkg: Option<Symbol>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let _pkg_guard = pkg.map(|p| self.enter_package_guarded_sym(p));
        let save = self.open_block_env_tier();
        let saved_pending = std::mem::take(&mut self.coherence.pending_local_updates);
        let saved_in_code_block =
            std::mem::replace(&mut self.regex_state.in_regex_code_block, false);
        let saved_readonly = self.lexicals.take_readonly_state();
        let result = f(self);
        self.lexicals.restore_readonly_state(saved_readonly);
        self.regex_state.in_regex_code_block = saved_in_code_block;
        self.coherence.pending_local_updates = saved_pending;
        let closed = self.close_block_env_tier(save);
        let mut base = closed.base;
        for (key, value) in closed.writes.iter() {
            if key.is_dynamic_var_env_key()
                && base
                    .get_sym(*key)
                    .is_some_and(|old| !old.same_binding(value))
            {
                base.insert_sym(*key, value.clone());
            }
        }
        self.env = base;
        result
    }

    /// [`Self::run_regex_sub_eval`] over a copy of the current env.
    ///
    /// Cost: O(1), plus `f`.
    pub(in crate::runtime) fn run_regex_sub_eval_here<R>(
        &mut self,
        pkg: Option<Symbol>,
        f: impl FnOnce(&mut Self) -> R,
    ) -> R {
        let env = self.env.clone();
        self.run_regex_sub_eval(env, pkg, f)
    }
}
