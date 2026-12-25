//! The registration half of `regex_token_closure`: capture the declaring
//! frame's variables each of a grammar's rules names (#17872).

use super::*;
use crate::symbol::Symbol;

impl Interpreter {
    /// Capture, for every rule `owner` declares, the declaring frame's
    /// variables its pattern names, as shared cells: the rule analogue of
    /// [`Self::capture_declared_method_envs`]. Runs on every entry of the
    /// declaring frame (a kept lexical grammar re-captures), replacing the
    /// rule's previous capture.
    // Cost: O(t + r * (p + s)), t = all registered rules, r = the owner's rules, p = a rule's pattern
    // length, s = the frame's outer lexical slots.
    pub(crate) fn capture_declared_token_envs(
        &mut self,
        code: &CompiledCode,
        owner: &str,
        outer_lexical_slots: &[(Symbol, u32)],
    ) {
        if outer_lexical_slots.is_empty()
            && code.sub_decl_plans.is_empty()
            && code.lexsub_refs.is_empty()
        {
            return;
        }
        let owner_sym = Symbol::intern(owner);
        let rules: Vec<(Symbol, Vec<String>)> = {
            let registry = self.types.routines();
            registry
                .token_defs
                .iter()
                .filter(|(_, defs)| defs.first().is_some_and(|def| def.package == owner_sym))
                .map(|(_, defs)| {
                    let key = defs
                        .first()
                        .map(|def| crate::qualified::qualified(def.package, def.name));
                    let patterns = defs
                        .iter()
                        .filter_map(|def| {
                            crate::runtime::regex::regex_token_closure::rule_body_pattern(&def.body)
                        })
                        .collect();
                    (key, patterns)
                })
                .filter_map(|(key, patterns)| key.map(|k| (k, patterns)))
                .collect()
        };
        for (key, patterns) in rules {
            self.capture_token_env(code, key, &patterns, outer_lexical_slots);
        }
    }

    /// Capture rule `key`'s declaring scope: the frame variables among
    /// `outer_lexical_slots` that one of its candidate `patterns` names, boxed
    /// into shared cells and kept in `Registry::token_captures`.
    // Cost: O(p * s), p = the patterns' total length, s = the slots.
    pub(crate) fn capture_token_env(
        &mut self,
        code: &CompiledCode,
        key: Symbol,
        patterns: &[String],
        outer_lexical_slots: &[(Symbol, u32)],
    ) {
        {
            let slots: Vec<(Symbol, usize)> = outer_lexical_slots
                .iter()
                .filter(|(sym, _)| {
                    sym.with_str(|name| {
                        // A twigil name (`&?ROUTINE`, `$*dyn`, `$?LINE`) is not
                        // a lexical the rule closes over: its value is the
                        // rule's own or the dynamic caller's.
                        !name
                            .trim_start_matches(['$', '@', '%', '&'])
                            .starts_with(['?', '*', '!', '.', '^', '=', '~'])
                            && crate::env::is_plain_user_lexical(name)
                            && patterns.iter().any(|pattern| {
                                crate::runtime::regex::regex_token_closure::pattern_names_var(
                                    pattern, name,
                                )
                            })
                    })
                })
                .map(|(sym, slot)| (*sym, *slot as usize))
                .collect();
            // Live, not a snapshot: the rule may run while the frame still
            // does, and a write on either side must reach the other.
            for (_, slot) in &slots {
                self.box_decl_local_cell_any_sigil(code, *slot);
            }
            let mut entries: Vec<(String, Value)> = slots
                .iter()
                .filter_map(|(sym, slot)| {
                    self.locals
                        .get(*slot)
                        .map(|value| (sym.resolve().to_string(), value.clone()))
                })
                .collect();
            entries.extend(self.token_lexsub_bindings(code, patterns, outer_lexical_slots));
            if entries.is_empty() {
                return;
            }
            crate::runtime::regex::regex_token_closure::note_token_capture();
            self.types
                .routines_mut()
                .token_captures
                .insert(key, std::sync::Arc::new(entries));
        }
    }

    /// Record the lexical types (`my grammar In { ... }` of the enclosing
    /// body) that a rule's pattern names as the head of a qualified subrule
    /// (`<.In::t>`), so the rule still finds them when it runs after the
    /// body's scope is gone (#21471). A lexical type's storage name is
    /// declaration-specific (`In\0<id>`), and only its lexical binding maps
    /// the written `In` to it; the binding is kept as
    /// `RoutineTables::token_lexical_types[Pkg::In]`, which
    /// `qualified_token_identity` reads when a resolution tries the name
    /// under the declaring package `Pkg` — static analyses (the prefilter,
    /// the LTM NFA) included, which run outside any match window.
    // Cost: O(p), p = the pattern's length, plus one lexical lookup per
    // qualified head.
    pub(crate) fn note_token_lexical_types(&mut self, body: &[Stmt]) {
        let Some(pattern) = crate::runtime::regex::regex_token_closure::rule_body_pattern(body)
        else {
            return;
        };
        let package = self.current_package_sym();
        for head in qualified_subrule_heads(&pattern) {
            let head = Symbol::intern(head);
            let Some(ValueView::Package(identity)) = self
                .lexical_type_binding_sym(head)
                .as_ref()
                .map(Value::view)
            else {
                continue;
            };
            let key = crate::qualified::qualified(package, head);
            if identity == key {
                continue;
            }
            let mut tables = self.types.routines_mut();
            if tables.token_lexical_types.get(&key) != Some(&identity) {
                tables.token_lexical_types.insert(key, identity);
                crate::runtime::regex_parse::TOKEN_DEFS_GEN
                    .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
            }
        }
    }
}

/// The package heads of the qualified subrule calls in `pattern`
/// (`In` of `<.In::t>`, `<In::t>`, `<?In::t>`), first segment only.
// Cost: O(p), p = the pattern's length.
fn qualified_subrule_heads(pattern: &str) -> Vec<&str> {
    let mut heads = Vec::new();
    let bytes = pattern.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] != b'<' {
            i += 1;
            continue;
        }
        let mut j = i + 1;
        while j < bytes.len() && matches!(bytes[j], b'.' | b'?' | b'!') {
            j += 1;
        }
        let start = j;
        while j < bytes.len()
            && (bytes[j].is_ascii_alphanumeric() || matches!(bytes[j], b'_' | b'-'))
        {
            j += 1;
        }
        if j > start && bytes.get(j..j + 2) == Some(&b"::"[..]) {
            heads.push(&pattern[start..j]);
        }
        i = j.max(i + 1);
    }
    heads
}
