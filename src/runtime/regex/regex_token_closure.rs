//! A `token` / `rule` / `regex` declared in a grammar closes over the scope
//! the grammar is declared in (#17872).
//!
//! ```raku
//! sub mk() { my $m = "q"; my grammar K { token TOP { x <?{ $m eq "q" }> } }; K }
//! say so mk().parse("x");   # True
//! ```
//!
//! A grammar does not match a rule's body value: it resolves the rule by name,
//! re-parses its pattern text and matches the result in the env of whoever
//! runs the match, so a lexical of the declaring routine or block is unbound
//! there once that scope has returned. Methods have the same problem and solve
//! it at registration (`capture_declared_method_envs`): the declaring frame's
//! slots a method reads are boxed into shared cells and kept on the method.
//! Rules get the same capture, kept per rule in [`Registry::token_captures`],
//! and installed for the rule's resolve-and-match window next to its qq
//! thunks ([`Interpreter::install_subrule_token_capture`]), so the pattern's
//! interpolation, its code blocks and its match-time `$var` atoms all read the
//! declaring scope's variables, and a write reaches them.
//!
//! [`Registry::token_captures`]: crate::runtime::routine_tables::RoutineTables::token_captures

use crate::value::StmtConstantExt;
use std::sync::atomic::{AtomicBool, Ordering};

use super::super::*;
use super::regex_dynparams::SavedDynParams;

/// Set the first time a rule's declaring scope is captured, so every other
/// program skips the per-subrule lookup behind one relaxed load.
static ANY_TOKEN_CAPTURE: AtomicBool = AtomicBool::new(false);

/// Set once a rule that holds variables of the routine around its declaration
/// has run.
static ANY_RULE_OWN_NAMES: AtomicBool = AtomicBool::new(false);

// Cost: O(1).
pub(super) fn any_rule_own_names() -> bool {
    ANY_RULE_OWN_NAMES.load(Ordering::Relaxed)
}

/// Note that a rule capture exists (see [`ANY_TOKEN_CAPTURE`]).
pub(crate) fn note_token_capture() {
    ANY_TOKEN_CAPTURE.store(true, Ordering::Relaxed);
    TOKEN_CAPTURE_EPOCH.fetch_add(1, Ordering::Relaxed);
}

/// Bumped by every write to the token-capture table ([`note_token_capture`]
/// runs before each), so a call plan that read the table knows it is stale
/// (ADR-22757 R1).
pub(crate) static TOKEN_CAPTURE_EPOCH: std::sync::atomic::AtomicU64 =
    std::sync::atomic::AtomicU64::new(0);

/// The pattern text of a rule body: the regex value its declaration
/// evaluates to.
pub(crate) fn rule_body_pattern(body: &[Stmt]) -> Option<String> {
    body.iter().rev().find_map(|stmt| match stmt.expr_or_return_constant() {
        Some(v) => match v.view() {
            ValueView::Regex(pat) => Some(pat.to_string()),
            ValueView::RegexWithAdverbs(a) => Some(a.pattern.to_string()),
            _ => None,
        },
        _ => None,
    })
}

/// Whether `pattern` names the variable filed under the env key `key` (a
/// scalar's key carries no sigil; `@a`, `%h`, `&c` keep theirs): the sigiled
/// spelling followed by a character that cannot continue the name.
// Cost: O(n), n = the pattern's length.
pub(crate) fn pattern_names_var(pattern: &str, key: &str) -> bool {
    let spelled = if key.starts_with(['@', '%', '&', '$']) {
        std::borrow::Cow::Borrowed(key)
    } else {
        std::borrow::Cow::Owned(format!("${key}"))
    };
    pattern.match_indices(spelled.as_ref()).any(|(at, _)| {
        let rest = &pattern[at + spelled.len()..];
        let mut tail = rest.chars();
        match tail.next() {
            None => true,
            Some(c) if c.is_alphanumeric() || c == '_' => false,
            // `$a-b` is the kebab name `a-b`; `$a-1` is `$a` minus one.
            Some('-' | '\'') => !tail.next().is_some_and(|n| n.is_alphabetic() || n == '_'),
            Some(_) => true,
        }
    })
}

impl crate::runtime::routine_tables::RoutineTables {
    /// The captured declaring scope of rule candidate `def`. A rule of a role
    /// closes over what is around the role, whichever class composes it.
    // Cost: O(1), a map probe or two.
    fn token_capture(&self, def: &FunctionDef) -> Option<&std::sync::Arc<Vec<(String, Value)>>> {
        let of = |package| {
            let key = crate::qualified::qualified(package, def.name);
            self.token_captures.get(&key)
        };
        def.composed_role.and_then(of).or_else(|| of(def.package))
    }
}

impl Interpreter {
    /// Bind the captured declaring scope of rule candidate `def` in `env` where
    /// `env` has no binding of that name, for a caller that restores `env`
    /// afterwards (the body render in `eval_token_def`).
    // Cost: O(c), c = the captured variables; one relaxed load when no rule
    // has a capture.
    pub(crate) fn install_token_def_capture(&mut self, def: &FunctionDef) {
        if !ANY_TOKEN_CAPTURE.load(Ordering::Relaxed) {
            return;
        }
        let captured = self
            .types.routines()
            .token_capture(def)
            .cloned();
        for (key, value) in captured.iter().flat_map(|c| c.iter()) {
            if !self.env.contains_key(key) {
                self.env.insert(key.clone(), value.clone());
            }
        }
    }

    /// Bind the captured declaring scope of rule candidate `def` in `env`, over
    /// the bindings it has, for a caller that restores `env` afterwards.
    // Cost: O(c), c = the captured variables; one relaxed load when no rule
    // has a capture.
    pub(in crate::runtime::regex) fn bind_token_def_capture(&mut self, def: &FunctionDef) {
        if !ANY_TOKEN_CAPTURE.load(Ordering::Relaxed) {
            return;
        }
        let captured = self.types.routines().token_capture(def).cloned();
        for (key, value) in captured.iter().flat_map(|c| c.iter()) {
            if key != Self::regex_own_names_key().as_str() {
                self.env.insert(key.clone(), value.clone());
            }
        }
    }

    /// Tell the rule about to run which variables of its declaring routine it
    /// holds (`regex_own_names_key`, `names`), noting the shadowed list in
    /// `saved`. `with_regex_rule_package_context` hands the list to the code of
    /// the rule, and not to the rules it calls.
    // Cost: O(1).
    pub(in crate::runtime) fn install_rule_own_names(
        &mut self,
        names: &Value,
        saved: &mut SavedDynParams,
    ) {
        ANY_RULE_OWN_NAMES.store(true, Ordering::Relaxed);
        let key = Self::rule_own_names_key();
        saved.push((key.resolve().to_string(), self.env.get_sym(key).cloned()));
        self.env.insert_sym(key, names.clone());
    }

    /// Bind rule `name`'s captured declaring scope for its resolve-and-match
    /// window, appending the shadowed bindings to `prior`, the rule's
    /// parameters (restored by [`Self::restore_subrule_dynamic_params`]). Each captured variable is
    /// the declaring frame's shared cell, so a write in the rule reaches it.
    // Cost: O(c * p) to bind, c = the captured variables of the rule's
    // candidates, p = the bindings of `prior`, plus the (memoized) candidate lookup; one relaxed load when
    // no rule has a capture.
    pub(crate) fn install_subrule_token_capture(
        &mut self,
        name: &str,
        pkg: Symbol,
        prior: Option<SavedDynParams>,
    ) -> Option<SavedDynParams> {
        let prior = match self.install_held_rule_scope(name, prior) {
            Ok(installed) => return installed,
            Err(prior) => prior,
        };
        if !ANY_TOKEN_CAPTURE.load(Ordering::Relaxed) {
            return prior;
        }
        let defs = self.resolve_token_defs_in_pkg(name, pkg);
        let captured: Vec<(String, Value)> = {
            let registry = self.types.routines();
            defs.iter()
                .filter_map(|def| {
                    registry.token_capture(def).cloned()
                })
                .flat_map(|entries| entries.iter().cloned().collect::<Vec<_>>())
                .collect()
        };
        if captured.is_empty() {
            return prior;
        }
        let mut saved = prior.unwrap_or_default();
        for (key, value) in captured {
            if key == Self::regex_own_names_key().as_str() {
                self.install_rule_own_names(&value, &mut saved);
                continue;
            }
            // A parameter of the rule hides the variable around the grammar.
            // Any other binding the env has is the captured one itself, or a
            // variable of the same name of the code that calls the rule.
            let bound = self.env.get(&key);
            if saved.iter().any(|(param, _)| *param == key)
                || bound.is_some_and(|bound| bound.same_binding(&value))
            {
                continue;
            }
            saved.push((key.clone(), bound.cloned()));
            self.env.insert(key, value);
        }
        (!saved.is_empty()).then_some(saved)
    }

    /// Whether a candidate of rule `name` from `pkg` has a captured
    /// declaring scope, which [`Self::install_subrule_token_capture`] binds.
    // Cost: O(d), d = the candidates (a memoized lookup); one relaxed load
    // when no rule has a capture.
    pub(in crate::runtime::regex) fn subrule_has_token_captures(
        &self,
        name: &str,
        pkg: Symbol,
    ) -> bool {
        if self.held_rule_scope(name).is_some() {
            return true;
        }
        if !ANY_TOKEN_CAPTURE.load(Ordering::Relaxed) {
            return false;
        }
        let defs = self.resolve_token_defs_in_pkg(name, pkg);
        let registry = self.types.routines();
        defs.iter().any(|def| {
            registry
                .token_capture(def)
                .is_some_and(|entries| !entries.is_empty())
        })
    }
}

#[cfg(test)]
mod tests {
    use super::pattern_names_var;

    #[test]
    fn finds_whole_variable_names() {
        assert!(pattern_names_var("x <?{ $m eq 1 }>", "m"));
        assert!(pattern_names_var("x $m", "m"));
        assert!(!pattern_names_var("x $mm", "m"));
        assert!(pattern_names_var("$a-1", "a"));
        assert!(!pattern_names_var("$a-b", "a"));
        assert!(pattern_names_var("<@w>", "@w"));
        assert!(!pattern_names_var("x", "m"));
    }
}
