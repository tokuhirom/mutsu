//! A `my token` / `my rule` / `my regex` declared in a class, grammar or role
//! body (#21416).
//!
//! rakudo binds such a declaration as the lexical `&name` of the body: it is
//! no method of the package, so `.^methods`, `G.name`, `G.parse(:rule<name>)`
//! and `<G::name>` do not see it, and it does not shadow a rule of the same
//! name that the package inherits or composes. An unqualified `<name>` in a
//! rule of the body calls it, because rakudo's regex compiler checks the
//! lexical scope for a `&name` regex before it falls back to a method call.
//! A dotted `<.name>` is always a method call: it never reaches the lexical
//! (#22244), so the registry walk for a silent spec runs under
//! [`hide_lexical_tokens`].
//!
//! mutsu re-parses a rule's pattern text at match time and resolves its
//! subrules through the `token_defs` registry, so the lexical lives there too,
//! under the key `Package::&name` — a spelling no method lookup produces.
//!
//! Visibility is per declaring body (#22244). A role body runs in, and
//! registers its rules under, the class composing it, so
//! `FunctionDef::composed_role` keeps the role that declared a rule and
//! [`DeclScopes`] the one that declared each lexical. When a rule's
//! pattern is instantiated, its plain `<name ...>`, `<?name>` and `<!name>`
//! calls of a lexical of the same body are bound to it
//! ([`bind_lexical_subrule_refs`]); the unqualified registry walk
//! ([`crate::runtime::type_state::TypeState::collect_lexical_token_defs`],
//! [`Interpreter::collect_lexical_token_patterns`]) consults only the
//! package's own body's lexicals, ahead of its rules, and every other
//! lexical only when no rule of the name exists at all (a char-class item
//! such as `<+name>`, which the binding leaves alone).
//!
//! TODO: a lexical is in scope from its declaration on in rakudo; a rule
//! written before the `my token` calls the method instead. The binding does
//! not check the order, so mutsu calls the lexical where rakudo would die.

use crate::value::StmtConstantExt;
use super::*;
use std::sync::atomic::{AtomicBool, Ordering};

/// Set the first time a body-lexical rule is registered, so every other
/// program skips the extra registry probe behind one relaxed load.
static ANY_LEXICAL_TOKEN: AtomicBool = AtomicBool::new(false);

thread_local! {
    /// Set while a dotted `<.name>` call resolves: the registry walk then
    /// skips every body-lexical rule (#22244).
    static LEXICAL_TOKENS_HIDDEN: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// Which body a lexical rule was declared in, when that is not the
/// package it is registered under: a role body runs in (and registers its
/// rules under) the class composing it, so a composed role's `my token x`
/// and its rules all land in the class's registry. Lexical visibility is per
/// body, so the role is remembered here (#22244).
#[derive(Default)]
struct DeclScopes {
    /// (registered package, lexical rule name) -> the role whose body
    /// declared it.
    lexicals: std::collections::HashMap<(Symbol, Symbol), Symbol>,
    /// (registered package, rule name) -> the package of the routine that
    /// declared it, for a rule a method of a class outside any package
    /// declares: such a method runs in `GLOBAL`, so its `my regex` registers
    /// there (#24241).
    routines: std::collections::HashMap<(Symbol, Symbol), Symbol>,
}

static DECL_SCOPES: std::sync::LazyLock<std::sync::RwLock<DeclScopes>> =
    std::sync::LazyLock::new(Default::default);

/// The package `&name` answers for the rule `def`: the body it was declared
/// in, or for a rule of a method that runs in `GLOBAL`, the method's class
/// (#24241).
// Cost: O(1); for a rule registered in `GLOBAL`, one read lock and a hash probe.
pub(crate) fn rule_declaring_package(def: &FunctionDef) -> Symbol {
    let scope = rule_scope(def);
    if !crate::qualified::is_global_package(scope) {
        return scope;
    }
    DECL_SCOPES
        .read()
        .ok()
        .and_then(|s| s.routines.get(&(scope, def.name)).copied())
        .unwrap_or(scope)
}

/// The body `def` was declared in: its composing role, else its package.
// Cost: O(1).
fn rule_scope(def: &FunctionDef) -> Symbol {
    def.composed_role.unwrap_or(def.package)
}

/// The body that declared `package`'s lexical rule `name`, `None` when the
/// package has no such lexical.
// Cost: one read lock and a hash probe.
fn lexical_scope(package: Symbol, name: Symbol) -> Option<Symbol> {
    DECL_SCOPES
        .read()
        .ok()
        .and_then(|s| s.lexicals.get(&(package, name)).copied())
}

/// Whether `package`'s lexical rule `name` was declared in the package's own
/// body (not in a role composed into it).
// Cost: as `lexical_scope`.
pub(crate) fn lexical_is_packages_own(package: &str, name: &str) -> bool {
    let package = Symbol::intern(package);
    lexical_scope(package, Symbol::intern(name)).is_none_or(|scope| scope == package)
}

/// Whether any body-lexical rule was ever registered.
// Cost: one relaxed load.
pub(crate) fn lexical_tokens_exist() -> bool {
    ANY_LEXICAL_TOKEN.load(Ordering::Relaxed)
}

/// Restores the previous [`LEXICAL_TOKENS_HIDDEN`] state on drop.
pub(crate) struct LexicalTokensHidden(bool);

impl Drop for LexicalTokensHidden {
    fn drop(&mut self) {
        LEXICAL_TOKENS_HIDDEN.with(|h| h.set(self.0));
    }
}

/// Hide (`hide = true`) or show the body-lexical rules from the registry
/// walk until the returned guard drops. A spec resolution passes
/// `spec.silent`: a dotted `<.name>` is a method call in rakudo and never
/// reaches a `my token name` (#22244).
// Cost: O(1).
pub(crate) fn hide_lexical_tokens(hide: bool) -> LexicalTokensHidden {
    LexicalTokensHidden(LEXICAL_TOKENS_HIDDEN.with(|h| h.replace(hide)))
}

/// The registry key of `scope`'s lexical rule `name`, when one may exist.
// Cost: O(|name|) when any lexical rule was ever registered (one format and
// one interner probe), else one relaxed load.
fn lexical_token_key(scope: &str, name: &str) -> Option<Symbol> {
    if !ANY_LEXICAL_TOKEN.load(Ordering::Relaxed) || LEXICAL_TOKENS_HIDDEN.with(|h| h.get()) {
        return None;
    }
    let lexical = Symbol::lookup(&format!("&{name}"))?;
    Some(crate::qualified::qualified(Symbol::intern(scope), lexical))
}

/// `pattern` (the body of rule `def`) with every plain call of one of the
/// lexical rules declared in the same body bound to it: `<name ...>` becomes
/// `<name=.Package::&name ...>` and `<?name>`/`<!name>` become
/// `<?Package::&name>`/`<!Package::&name>`, so the call reaches the lexical
/// wherever the rule runs, and no other rule's `<name>` does (#22244). A
/// composed role's `my token comment` is in scope of the role's own rules
/// only; a rule of another role calls the method `comment`.
///
/// `None` when nothing is bound. Aliased (`<a=name>`), dotted (`<.name>`) and
/// char-class (`<+name>`) references are left alone: a dotted call is a
/// method call, and the other two still reach the lexical through the
/// registry walk's fallback. Rewriting is idempotent: a bound reference is
/// followed by `=` or names a qualified rule.
// Cost: one relaxed load when no lexical rule exists; else O(p + k * |name|),
// p = pattern bytes, k = `<ident` atoms (an interner probe and a scope-table
// probe each).
pub(crate) fn bind_lexical_subrule_refs(def: &FunctionDef, pattern: &str) -> Option<String> {
    let package = def.package;
    if !lexical_tokens_exist() || package.is_empty() || !pattern.contains('<') {
        return None;
    }
    let scope = rule_scope(def);
    let pkg = package.resolve();
    let bytes = pattern.as_bytes();
    let mut out: Option<String> = None;
    let mut copied = 0usize;
    let mut i = 0usize;
    while i < bytes.len() {
        if bytes[i] != b'<' || (i > 0 && bytes[i - 1] == b'\\') {
            i += 1;
            continue;
        }
        let mut j = i + 1;
        let assertion = matches!(bytes.get(j), Some(b'?') | Some(b'!'));
        if assertion {
            j += 1;
        }
        let start = j;
        if !bytes.get(j).is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_') {
            i += 1;
            continue;
        }
        while j < bytes.len() {
            let b = bytes[j];
            let joiner = (b == b'-' || b == b'\'')
                && bytes.get(j + 1).is_some_and(|n| n.is_ascii_alphabetic() || *n == b'_');
            if b.is_ascii_alphanumeric() || b == b'_' || joiner {
                j += 1;
            } else {
                break;
            }
        }
        let ident = &pattern[start..j];
        let follows = &pattern[j..];
        let plain_end = follows.starts_with('>')
            || follows.starts_with('(')
            || follows.starts_with(char::is_whitespace)
            || follows
                .strip_prefix(':')
                .is_some_and(|args| !args.starts_with([':', 's']));
        if !plain_end || ident == "sym" {
            i = j;
            continue;
        }
        if Symbol::lookup(ident)
            .is_none_or(|name| lexical_scope(package, name) != Some(scope))
        {
            i = j;
            continue;
        }
        let buf = out.get_or_insert_with(|| String::with_capacity(pattern.len() + 32));
        buf.push_str(&pattern[copied..start]);
        if assertion {
            buf.push_str(&format!("{pkg}::&{ident}"));
        } else {
            buf.push_str(&format!("{ident}=.{pkg}::&{ident}"));
        }
        copied = j;
        i = j;
    }
    let mut buf = out?;
    buf.push_str(&pattern[copied..]);
    Some(buf)
}

impl Interpreter {
    /// Register a class/grammar/role body's `my token name` as the body's
    /// lexical rule: under `Package::&name`, never as the method `name`.
    pub(crate) fn register_lexical_token_decl(
        &mut self,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        body: &[Stmt],
        multi: bool,
        source_line: Option<i64>,
    ) -> Result<(), RuntimeError> {
        let package = self.current_package();
        let resolved = self.resolve_deferred_decl_name(name)?;
        let name = resolved.as_deref().unwrap_or(name);
        let def = self.token_function_def(&package, name, params, param_defs, body, source_line);
        let lexical_name = format!("&{name}");
        Symbol::intern(&lexical_name);
        ANY_LEXICAL_TOKEN.store(true, Ordering::Relaxed);
        if let Ok(mut scopes) = DECL_SCOPES.write() {
            let key = (Symbol::intern(&package), Symbol::intern(name));
            let scope = self.composing_role_body(&package).unwrap_or(key.0);
            scopes.lexicals.insert(key, scope);
        }
        self.insert_token_def_in(&package, &lexical_name, def, multi);
        Ok(())
    }

    /// Remember which class's method declares the rule `name` that is being
    /// registered in `package` ([`DeclScopes::routines`]); a rule declared by
    /// anything else forgets an earlier one of that name.
    // Cost: O(1); one lock only for a rule registered in `GLOBAL`.
    pub(crate) fn note_rule_declaring_routine(&self, package: &str, name: &str) {
        let key = (Symbol::intern(package), Symbol::intern(name));
        if !crate::qualified::is_global_package(key.0) {
            return;
        }
        let owner = self
            .routine_stack_top()
            .map(|frame| frame.package)
            .filter(|owner| !owner.is_empty() && !crate::qualified::is_global_package(*owner));
        let Ok(mut scopes) = DECL_SCOPES.write() else {
            return;
        };
        match owner {
            Some(owner) => {
                scopes.routines.insert(key, owner);
            }
            None => {
                scopes.routines.remove(&key);
            }
        }
    }

    /// [`TypeState::regex_routine_defs`], and for a `my regex` that a role's
    /// method declared while it ran for the class composing the role, which
    /// is where the rule is registered, the one in reach that answers
    /// `package`.
    ///
    /// [`TypeState::regex_routine_defs`]: crate::runtime::type_state::TypeState::regex_routine_defs
    // Cost: as `regex_routine_defs`, then one `resolve_token_defs`.
    pub(crate) fn declarations_of_regex(
        &self,
        package: Symbol,
        name: Symbol,
    ) -> Option<Vec<std::sync::Arc<FunctionDef>>> {
        self.types.regex_routine_defs(package, name).or_else(|| {
            self.resolve_token_defs(name.as_str()).filter(|defs| {
                defs.first()
                    .is_some_and(|def| rule_declaring_package(def) == package)
            })
        })
    }

    /// The role whose body is running composed into `package`, if any.
    // Cost: O(1).
    pub(crate) fn composing_role_body(&self, package: &str) -> Option<Symbol> {
        self.frame_fixtures()
            .and_then(|f| f.role)
            .filter(|role| role.as_str() != package)
    }

    /// The `FunctionDef` a `token`/`rule`/`regex` declaration registers.
    pub(crate) fn token_function_def(
        &self,
        package: &str,
        name: &str,
        params: &[String],
        param_defs: &[ParamDef],
        body: &[Stmt],
        source_line: Option<i64>,
    ) -> FunctionDef {
        FunctionDef {
            is_cached: false,
            package: Symbol::intern(package),
            name: Symbol::intern(name),
            params: params.to_vec().into(),
            param_defs: param_defs.to_vec().into(),
            body: body.to_vec(),
            is_test_assertion: false,
            is_hidden_from_backtrace: false,
            is_implementation_detail: false,
            is_rw: false,
            is_raw: false,
            declarator: crate::ast::RoutineDeclarator::Sub,
            empty_sig: false,
            is_stub: crate::runtime::registration::is_stub_routine_body(body),
            return_type: None,
            is_default: false,
            deprecated_message: None,
            op_prec: None,
            source_file: self.current_source_file(),
            source_line,
            decl_order: crate::runtime::resolution::next_decl_order(),
            scope_depth: 0,
            parse_order: None,
            compiled: Default::default(),
            dispatchee_host: Default::default(),
            body_fp_cache: std::sync::OnceLock::new(),
            captured_readonly_host: Default::default(),
            body_facts_cache: std::sync::OnceLock::new(),
            composed_role: self.composing_role_body(package),
            routine_host: Default::default(),
        }
    }


    /// [`crate::runtime::type_state::TypeState::collect_lexical_token_defs`] for the pattern-text resolution:
    /// (pattern, dispatch package, declaration package, no `:sym<..>` key).
    // Cost: as `collect_lexical_token_defs`.
    pub(crate) fn collect_lexical_token_patterns(
        &self,
        scope: &str,
        name: &str,
        out: &mut Vec<(String, Symbol, Symbol, Option<String>)>,
        seen: &mut std::collections::HashSet<Option<String>>,
    ) {
        if seen.contains(&None) {
            return;
        }
        let Some(key) = lexical_token_key(scope, name) else {
            return;
        };
        let Some(found) = self.types.routines().token_defs.get(&key).cloned() else {
            return;
        };
        let before = out.len();
        for def in found.iter() {
            if let Some(p) = Self::token_pattern_from_def(def) {
                out.push((p, def.package, self.types.rule_code_package(def), None));
            }
        }
        if out.len() > before {
            seen.insert(None);
        }
    }
}

impl Interpreter {
    /// The body-lexical rule `name` (`my regex name` of a class body) in scope
    /// where the executing routine was written, as its Regex value (#21432).
    ///
    /// A regex literal in a method of the class resolves its subrules in
    /// another package (the match's), so it never reaches the class body's
    /// lexical through the registry walk; rakudo finds it lexically. Only the
    /// lexical keys are consulted: a package rule (`regex name` of the class)
    /// is a method, which `<name>` in a method's literal does not see.
    // Cost: one relaxed load when no lexical rule exists; else O(d * |name|),
    // d = the routine's package depth (a registry probe per enclosing package).
    pub(crate) fn frame_lexical_regex(&self, name: &str) -> Option<Value> {
        if !ANY_LEXICAL_TOKEN.load(Ordering::Relaxed)
            || name.is_empty()
            || crate::qualified::is_qualified_str(name)
        {
            return None;
        }
        let frame = self.routine_stack_top()?;
        for scope in crate::qualified::package_ancestors(frame.package) {
            let key = lexical_token_key(scope.as_str(), name)?;
            let Some(defs) = self.types.routines().token_defs.get(&key).cloned() else {
                continue;
            };
            let def = defs.first()?;
            let mut effective = def.body.iter().filter(|s| !matches!(s, Stmt::SetLine(..)));
            return match (effective.next(), effective.next()) {
                (Some(stmt), None)
                    if stmt.expr_constant().is_some_and(|lit| {
                        matches!(lit.view(), ValueView::Regex(_) | ValueView::RegexWithAdverbs(_))
                    }) =>
                {
                    stmt.expr_constant()
                }
                _ => None,
            };
        }
        None
    }
}

impl Interpreter {
    /// The declarations that the code variable `&name` answers: the rule
    /// `name` calls, else, for `&A::x`, the `our token x` of `A`'s body. The
    /// latter is no method of `A`, so `<A::x>` does not find it (#24695).
    // Cost: as `resolve_token_defs`, plus O(|name|) and four registry probes.
    pub(crate) fn code_variable_token_defs(
        &self,
        name: &str,
    ) -> Option<Vec<std::sync::Arc<FunctionDef>>> {
        self.resolve_token_defs(name).or_else(|| {
            let symbol = crate::qualified::known_symbol(name);
            let (package, token) = crate::qualified::split_qualified(symbol)?;
            let declared = self.types.routines().our_tokens.contains(&symbol);
            declared
                .then(|| self.types.regex_routine_defs(package, token))
                .flatten()
        })
    }
}

impl crate::runtime::type_state::TypeState {
    /// The declarations behind a `&name` regex value that answers `package`
    /// as its package: a rule of the package, a lexical rule of its body, or
    /// one that a method of it declared ([`DeclScopes::routines`]).
    // Cost: O(|name|) plus at most three registry probes.
    pub(crate) fn regex_routine_defs(
        &self,
        package: Symbol,
        name: Symbol,
    ) -> Option<Vec<std::sync::Arc<FunctionDef>>> {
        let routines = self.routines();
        let probe = |key: Symbol| routines.token_defs.get(&key).cloned();
        probe(crate::qualified::qualified(package, name))
            .or_else(|| probe(lexical_token_key(package.as_str(), name.as_str())?))
            .or_else(|| {
                let global = crate::symbol::wk::global_package();
                probe(crate::qualified::qualified(global, name)).filter(|defs| {
                    defs.first()
                        .is_some_and(|def| rule_declaring_package(def) == package)
                })
            })
    }

    /// Append `scope`'s lexical rule `name` to `defs` unless a nearer scope
    /// already supplied `name`, recording it in `seen` so the scope's own
    /// method `name` (and every ancestor's) is skipped after it.
    // Cost: O(|name|) plus one registry probe; one relaxed load when no
    // lexical rule exists.
    pub(crate) fn collect_lexical_token_defs(
        &self,
        scope: &str,
        name: &str,
        defs: &mut Vec<std::sync::Arc<FunctionDef>>,
        seen: &mut std::collections::HashSet<String>,
    ) {
        if seen.contains(name) {
            return;
        }
        let Some(key) = lexical_token_key(scope, name) else {
            return;
        };
        if let Some(found) = self.routines().token_defs.get(&key).cloned() {
            defs.extend(found);
            seen.insert(name.to_string());
        }
    }
}
