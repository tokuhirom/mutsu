//! The registration half of `regex_token_closure`: capture the declaring
//! frame's variables each of a grammar's rules names (#17872).

use super::*;
use crate::symbol::Symbol;

/// The `&name` of a variable around a type, and the routine of the type's body
/// that hides it.
type HidingRoutine = (Symbol, Value);

impl Interpreter {
    /// Capture, for every rule `owner` declares, the declaring frame's
    /// variables its pattern names, as shared cells: the rule analogue of
    /// [`Self::capture_declared_method_envs`]. Runs on every entry of the
    /// declaring frame (a kept lexical grammar re-captures), replacing the
    /// rule's previous capture. `subs` are the `sub`s of the type's body.
    // Cost: O(t + r * (p + s)), t = all registered rules, r = the owner's rules, p = a rule's pattern
    // length, s = the frame's outer lexical slots.
    pub(crate) fn capture_declared_token_envs(
        &mut self,
        code: &CompiledCode,
        owner: &str,
        subs: &[Symbol],
        outer_lexical_slots: &[(Symbol, u32)],
    ) {
        if outer_lexical_slots.is_empty()
            && code.sub_decl_plans.is_empty()
            && code.lexsub_refs.is_empty()
            && code.nested_routine_free_reads.is_empty()
            && code.token_decl_plans.is_empty()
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
                        .filter_map(|def| self.rule_capture_text(&def.body, &def.param_defs))
                        .collect();
                    (key, patterns)
                })
                .filter_map(|(key, patterns)| key.map(|k| (k, patterns)))
                .collect()
        };
        if rules.is_empty() {
            return;
        }
        let (hiding, slots) = self.split_hidden_slots(owner_sym, subs, outer_lexical_slots);
        for (key, patterns) in rules {
            self.capture_token_env(code, key, &patterns, &slots, &hiding);
        }
    }

    /// The variables `around` a type that its rules can mean, apart from the
    /// routines of the type's body that hide one: a `sub f` of the body hides a
    /// `&f` of the frame around it, and the rule's code holds the routine.
    /// `subs` are those of the body itself: the package has an `our sub` of a
    /// block in the body too, which hides nothing outside that block.
    // Cost: O(s * b), s = the variables, b = the body's subs, plus a code
    // object per routine that hides one.
    fn split_hidden_slots(
        &mut self,
        owner: Symbol,
        subs: &[Symbol],
        around: &[(Symbol, u32)],
    ) -> (Vec<HidingRoutine>, Vec<(Symbol, u32)>) {
        let mut hiding = Vec::new();
        let mut slots = Vec::with_capacity(around.len());
        for &(amp, slot) in around {
            let routine = amp.with_str(|name| {
                let sub = name.strip_prefix('&')?;
                if !subs.iter().any(|declared| declared.as_str() == sub) {
                    return None;
                }
                let _package = self.enter_package_guarded_sym(owner);
                self.routine_past_variable(sub)
            });
            match routine {
                Some(routine) => hiding.push((amp, routine)),
                None => slots.push((amp, slot)),
            }
        }
        (hiding, slots)
    }

    /// [`Self::capture_declared_token_envs`] for the rules in the body of the
    /// role `role`, which each composition registers as its own: what is around
    /// the role is the same for all of them.
    // Cost: O(b) for a body without rules, b = its statements; else as
    // `capture_declared_token_envs` for its rules, plus O(s * v), v = the
    // body's variables and the role's parameters.
    pub(super) fn capture_declared_role_token_envs(
        &mut self,
        code: &CompiledCode,
        role: &str,
        type_params: &[crate::ast::ParamDef],
        outer_lexical_slots: &[(Symbol, u32)],
    ) {
        let mut rules: Vec<(Symbol, Vec<String>)> = Vec::new();
        let mut own: Vec<Symbol> = Vec::new();
        let mut subs: Vec<Symbol> = Vec::new();
        {
            let registry = self.types.registry();
            let Some(def) = registry.roles.get(role) else {
                return;
            };
            for op in def.deferred_body.iter() {
                own.extend(op.declared_vars.iter().copied());
                if let Stmt::SubDecl { name, .. } = &op.raw {
                    subs.push(*name);
                }
                let (Stmt::TokenDecl {
                    name,
                    param_defs,
                    body,
                    ..
                }
                | Stmt::RuleDecl {
                    name,
                    param_defs,
                    body,
                    ..
                }) = &op.raw
                else {
                    continue;
                };
                let Some(pattern) = self.rule_capture_text(body, param_defs) else {
                    continue;
                };
                match rules.iter_mut().find(|(known, _)| known == name) {
                    Some((_, patterns)) => patterns.push(pattern),
                    None => rules.push((*name, vec![pattern])),
                }
            }
        }
        if rules.is_empty() {
            return;
        }
        own.extend(
            type_params
                .iter()
                .map(|param| Symbol::intern(&param.storage_name())),
        );
        let around: Vec<(Symbol, u32)> = outer_lexical_slots
            .iter()
            .filter(|(name, _)| !own.contains(name))
            .copied()
            .collect();
        let role = Symbol::intern(role);
        let (hiding, slots) = self.split_hidden_slots(role, &subs, &around);
        for (name, patterns) in rules {
            let key = crate::qualified::qualified(role, name);
            self.capture_token_env(code, key, &patterns, &slots, &hiding);
        }
    }

    /// The text that tells which variables around a rule it may name: its
    /// pattern, and the variables its signature's defaults and `where` clauses
    /// read. `None` without a pattern.
    // Cost: O(p + n), p = the pattern's length, n = the names the signature's
    // code reads; a signature compiled for no chunk yet is compiled here.
    pub(crate) fn rule_capture_text(
        &self,
        body: &[Stmt],
        params: &[crate::ast::ParamDef],
    ) -> Option<String> {
        let mut text = crate::runtime::regex::regex_token_closure::rule_body_pattern(body)?;
        for pd in params
            .iter()
            .filter(|pd| pd.default.is_some() || pd.where_constraint.is_some())
        {
            let Some(chunks) = self.param_chunks(pd) else {
                continue;
            };
            for chunk in chunks.where_chunk.iter().chain(&chunks.default_chunk) {
                let code = &chunk.code;
                for name in code.free_var_syms.iter().chain(&code.free_var_writes) {
                    let name = name.as_str();
                    if params.iter().any(|pd| pd.storage_name() == name) {
                        continue;
                    }
                    let sigil = if name.starts_with(['@', '%', '&', '$']) {
                        ""
                    } else {
                        "$"
                    };
                    text.push_str(&format!(" {sigil}{name}"));
                }
            }
        }
        Some(text)
    }

    /// Capture rule `key`'s declaring scope: the frame variables among
    /// `outer_lexical_slots` that one of its candidate `patterns` names, boxed
    /// into shared cells and kept in `Registry::token_captures`. `hiding` are
    /// the routines of the rule's type that hide a variable of the frame.
    // Cost: O(p * s), p = the patterns' total length, s = the slots.
    pub(crate) fn capture_token_env(
        &mut self,
        code: &CompiledCode,
        key: Symbol,
        patterns: &[String],
        outer_lexical_slots: &[(Symbol, u32)],
        hiding: &[HidingRoutine],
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
            // The rule may write them beside a read-only variable of the name.
            for (name, value) in &entries {
                self.decide_captured_cell(name, value);
            }
            // Code of the rule runs apart from the routine: it is told which
            // names mean the routine's variables, not the package's.
            let mut own_names = String::new();
            let in_routine = code.lexically_in_routine || code.is_routine;
            let has_code = patterns.iter().any(|pattern| pattern.contains('{'));
            if has_code && in_routine {
                for (sym, _) in &slots {
                    Self::add_regex_own_name(&mut own_names, *sym, true);
                }
            }
            // In a routine, also what the routine captured itself.
            if !self.routine_stack().is_empty() {
                let owner = crate::qualified::package_parent(key).map_or("GLOBAL", |p| p.as_str());
                for name in patterns
                    .iter()
                    .flat_map(|pattern| pattern_variables(pattern))
                {
                    let sym = Symbol::intern(&name);
                    if entries.iter().any(|(bound, _)| *bound == name) {
                        continue;
                    }
                    if let Some(value) = self.captured_variable_of_owner(sym, owner) {
                        if has_code && code.is_routine_scoped_free(sym) {
                            let own = code.hides_held.contains(&sym);
                            Self::add_regex_own_name(&mut own_names, sym, own);
                        }
                        entries.push((name, value));
                    }
                }
            }
            if !own_names.is_empty() {
                let key = Self::regex_own_names_key().resolve().to_string();
                entries.push((key, Value::str(own_names)));
            }
            entries.extend(self.token_lexsub_bindings(code, patterns, outer_lexical_slots, hiding));
            entries.extend(self.hold_rules_around_type(code, key, patterns));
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
            self.note_package_lexical_type(package, Symbol::intern(head));
        }
    }

    /// Record the `my` type that `stmt` declares in the body of the class or
    /// role `owner`, for a regex literal in a method of it (`<In::t>`,
    /// #24286): [`Self::note_token_lexical_types`] for code that runs later.
    // Cost: O(1) expected, one lexical lookup.
    pub(crate) fn note_body_lexical_type(&mut self, owner: Symbol, stmt: &Stmt) {
        if let Stmt::ClassDecl {
            name,
            is_lexical: true,
            ..
        } = stmt
        {
            let head = crate::qualified::unqualified_part(*name);
            self.note_package_lexical_type(owner, head);
        }
    }

    /// Keep in `scope`, the captured scope of the regex literal `base`, the
    /// grammars that its qualified subrule calls name (`<In::t>`), for a match
    /// outside the class that declares them.
    // Cost: O(p + h * d), p = the pattern's length, h = its qualified calls,
    // d = the routine's package depth.
    pub(crate) fn capture_regex_types(&self, base: &Value, scope: &mut crate::value::ValueMap) {
        let view = base.view();
        let pattern = match &view {
            ValueView::Regex(pattern) => pattern.as_str(),
            ValueView::RegexWithAdverbs(regex) => regex.pattern.as_str(),
            _ => return,
        };
        for head in qualified_subrule_heads(pattern) {
            let declared = self
                .frame_declared_types(Symbol::intern(head))
                .into_iter()
                .find(|owner| self.types.has_class(owner.as_str()));
            if let Some(owner) = declared {
                scope.insert(Self::regex_type_key(head), Value::package(owner));
            }
        }
    }

    /// Record what the lexical type `head` stands for in the body of `package`.
    // Cost: O(1) expected, one lexical lookup.
    fn note_package_lexical_type(&mut self, package: Symbol, head: Symbol) {
        let Some(ValueView::Package(identity)) = self
            .lexical_type_binding_sym(head)
            .as_ref()
            .map(Value::view)
        else {
            return;
        };
        let key = crate::qualified::qualified(package, head);
        if identity == key {
            return;
        }
        let mut tables = self.types.routines_mut();
        if tables.token_lexical_types.get(&key) != Some(&identity) {
            tables.token_lexical_types.insert(key, identity);
            crate::runtime::regex_parse::TOKEN_DEFS_GEN
                .fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        }
    }
}

/// The package heads of the qualified subrule calls in `pattern`
/// (`In` of `<.In::t>`, `<In::t>`, `<?In::t>`), first segment only.
// Cost: O(p), p = the pattern's length.
pub(crate) fn qualified_subrule_heads(pattern: &str) -> Vec<&str> {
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

/// The env keys of the variables that `pattern` names: `b` for `$b`, `@a` for
/// `@a`, `\c` for a word `c` of a pattern with code.
// Cost: O(p), p = the pattern's length.
fn pattern_variables(pattern: &str) -> Vec<String> {
    let mut names = CompiledCode::regex_closure_var_names(pattern);
    names.extend(CompiledCode::regex_kebab_var_names(pattern));
    names.retain(|name| crate::env::is_plain_user_lexical(name));
    // A term (`constant c`, `my \c`) that the pattern's code names has no
    // sigil to know it by: any word may be one.
    if pattern.contains(['{', '(']) {
        let words =
            pattern.split(|c: char| !(c.is_alphanumeric() || matches!(c, '_' | '-' | '\'')));
        names.extend(
            words
                .filter(|word| word.starts_with(|c: char| c.is_alphabetic() || c == '_'))
                .map(crate::runtime::term_names::term_key),
        );
    }
    names
}
