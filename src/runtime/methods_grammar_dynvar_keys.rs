//! Where a grammar rule's own `:my $*x` declarations are filed, and how a
//! rule call finds the ones it enters.
//!
//! A proto's candidates are separate rules: `token statement:sym<for> { …
//! :my $*in-loop = True; … }` declares `$*in-loop` for `statement:sym<for>`
//! only, and rakudo runs the declaration only when the match reaches it. The
//! table is therefore keyed by the candidate's full name, and a `<statement>`
//! call enters the proto body's declarations at the call and each candidate's
//! own when that candidate is entered (#20742). Keying every candidate under
//! the proto's bare name made one candidate's declaration run for all of
//! them, so a sibling candidate and its action saw the value.

use super::*;
use std::borrow::Cow;

impl Interpreter {
    /// The actual per-package MRO+registry scan `establish_grammar_dynamic_vars`
    /// memoizes. Pulled out so the cache-hit path never touches it.
    // Cost: O(t + p), t = the token registry's keys, p = the length of the
    // grammar's rule patterns (each scanned once for declarations).
    pub(super) fn compute_grammar_rule_dynvar_decls(
        &self,
        package: &str,
    ) -> crate::runtime::regex_grammar_state::RuleDynvarDecls {
        let mut packages = vec![package.to_string()];
        packages.extend(
            self.types.mro_readonly(package)
                .into_iter()
                .filter(|p| p != package),
        );
        let prefixes: Vec<String> = packages.iter().map(|p| format!("{p}::")).collect();
        // Filter on the interned `&'static str`: `Symbol::resolve` is
        // `as_str().to_owned()`, so spelling this with `resolve()` would build
        // (and drop) an owned `String` for every key in the registry on every
        // `.parse` call.
        let defs: Vec<(String, std::sync::Arc<FunctionDef>)> = self
            .types.routines()
            .token_defs
            .iter()
            .filter(|(k, _)| {
                let ks = k.as_str();
                prefixes.iter().any(|pre| ks.starts_with(pre.as_str()))
            })
            .flat_map(|(k, v)| {
                // `Pkg::rule` -> `rule`; `Pkg::rule:sym<x>` / `Pkg::rule:x`
                // -> `rule:sym<x>`, the candidate's own key.
                let ks = k.as_str();
                let name =
                    crate::qualified::last_segment(crate::qualified::known_symbol(ks)).as_str();
                let key = grammar_dynvar_rule_key(name).into_owned();
                v.iter().map(move |d| (key.clone(), d.clone()))
            })
            .collect();
        let mut per_rule = crate::runtime::regex_grammar_state::RuleDynvarDecls::default();
        for (rule, def) in &defs {
            let Some(pat) = Self::token_pattern_from_def(def) else {
                continue;
            };
            let mut rule_decls: Vec<String> = Vec::new();
            crate::runtime::methods_grammar::collect_dynamic_var_decls(&pat, &mut rule_decls);
            if !rule_decls.is_empty() {
                per_rule.entry(rule.clone()).or_default().extend(rule_decls);
            }
        }
        per_rule
    }


    /// Whether a call of the rule `name` enters declarations of its own (a
    /// proto's are its body's; each candidate's are entered with the
    /// candidate).
    // Cost: O(n), n = the name's length (one hash probe); O(1) when the
    // grammar declares no `:my $*x`.
    pub(crate) fn grammar_rule_declares_dynvars(&self, name: &str) -> bool {
        let table = &self.regex_state.grammar_rule_dynvar_decls;
        !table.is_empty() && table.contains_key(grammar_dynvar_rule_key(name).as_ref())
    }

    /// The declarations a match of `name` runs in: the rule's own, plus, when
    /// `sym` names the proto candidate the match dispatched to, that
    /// candidate's.
    // Cost: O(n + d), n = the name's length, d = the declarations copied.
    pub(crate) fn grammar_rule_dynvar_decls_for(
        &self,
        name: &str,
        sym: Option<&str>,
    ) -> Option<Vec<String>> {
        let table = &self.regex_state.grammar_rule_dynvar_decls;
        if table.is_empty() {
            return None;
        }
        let own = table.get(grammar_dynvar_rule_key(name).as_ref());
        let candidate = sym
            .filter(|_| !name.contains(':'))
            .and_then(|sym| table.get(&format!("{name}:sym<{sym}>")));
        match (own, candidate) {
            (None, None) => None,
            (Some(decls), None) | (None, Some(decls)) => Some(decls.clone()),
            (Some(own), Some(candidate)) => Some(own.iter().chain(candidate).cloned().collect()),
        }
    }

}

/// The key a rule's declarations are filed under: the bare name of a
/// plain rule or a proto (`statement`), and `rule:sym<x>` for a candidate
/// however its adverb is spelled (`statement:sym<for>`, `statement:for`,
/// `statement:<for>`). A package-qualified name is left as it is.
// Cost: O(n), n = the name's length; allocates only for a candidate name.
pub(crate) fn grammar_dynvar_rule_key(name: &str) -> Cow<'_, str> {
    let Some(colon) = name.find(':') else {
        return Cow::Borrowed(name);
    };
    if name[colon + 1..].starts_with(':') {
        return Cow::Borrowed(name);
    }
    match crate::runtime::Interpreter::extract_variant_ident(name) {
        Some(sym) => Cow::Owned(crate::runtime::methods_grammar_action_call::join_variant_name(
            &name[..colon],
            ":sym<",
            &sym,
            ">",
        )),
        None => Cow::Borrowed(name),
    }
}

impl crate::runtime::regex_grammar_state::RegexGrammarState {
    /// The declarations a proto candidate adds when it is entered: those of
    /// `name:sym<sym>`, without the proto body's, which its call entered.
    // Cost: O(n + d), n = the name's length, d = the declarations copied.
    pub(crate) fn grammar_candidate_dynvar_decls(
        &self,
        name: &str,
        sym: Option<&str>,
    ) -> Option<Vec<String>> {
        let table = &self.grammar_rule_dynvar_decls;
        if table.is_empty() || name.contains(':') {
            return None;
        }
        table.get(&format!("{name}:sym<{}>", sym?)).cloned()
    }
}
