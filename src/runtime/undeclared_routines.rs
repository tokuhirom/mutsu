//! Compile-time detection of calls to undeclared routines in the mainline.
//!
//! Rakudo resolves routine names at CHECK time (end of compilation), so a call
//! to a routine that is declared nowhere in the compilation unit aborts before
//! anything runs: `say 42; nosuchsub()` prints nothing and exits with
//! `===SORRY!=== ... Undeclared routine:\n    nosuchsub used at line 1`.
//!
//! The walk is the typed AST visitor (ADR-0137). It is deliberately
//! conservative in the safe direction: declarations
//! are collected *scope-blind* from the whole unit (a sub declared inside any
//! nested block or class suppresses the error even where raku's lexical
//! scoping would not), with one exception: a routine declared inside another
//! routine's body is visible only to the calls inside that body (#13111; see
//! [`scan`]). The check bails out entirely when the unit imports
//! names it cannot see through (`use`/`need`/`import`/`require`); a top-level
//! `use` the parse loaded is not one of them, as the interpreter that loaded
//! it names what it imports (#21406). A missed
//! construct can only produce a false *negative* (the call is then caught at
//! runtime as before), never a false positive, as long as every construct the
//! call-walker descends into also has its declarations collected — both are
//! gathered in the same traversal to keep them symmetric.

use crate::ast::{ConstantSigil, Stmt, UndeclaredRoutineCall};
use crate::value::{RuntimeError, RuntimeErrorCode, Value, ValueMap, ValueView};
use std::collections::HashSet;

use super::Interpreter;

mod begin_order;
mod conditional;

mod names;
pub(crate) mod operators;
mod package_scope;
mod resolve;
pub(crate) use begin_order::EarlyUse;
pub(crate) use operators::{bases as operator_bases, takes_any_arguments};
use names::{COMPILER_SPECIAL_CALL_NAMES, NATIVE_TYPE_NAMES};
pub(crate) use names::bare_name;
pub(crate) use names::CORE_TERM_CONSTANTS;

mod scan;
pub(super) mod unit_exports;
use scan::{LoadedUse, Scan};

/// Which compilation unit the scan judges.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ScanMode {
    /// A program, module or `require`d file.
    Mainline,
    /// An `EVAL`'d snippet. Its `use` statements do not end the check: the
    /// parser has already harvested the names they import
    /// (`parser::is_imported_function`), and the caller's own routines are in
    /// scope, so a still-unknown name is reported as rakudo does
    /// (`EVAL 'use Test; zork()'`). A capitalised callee (`Zork(1)`) is judged
    /// too: rakudo rejects an undeclared one at compile time
    /// ("Undeclared name"), and a type of that name suppresses it.
    Eval,
}

/// Whether a `use` of `module` imports no names at all (a pragma, `lib`).
pub(crate) fn module_imports_no_names(module: &str) -> bool {
    conditional::imports_no_routines(module)
}

/// Whether `name` is a routine mutsu knows about from *static* tables alone —
/// the compilation unit's own declarations, the built-in and Test routine
/// name lists, the native type-name coercions, the compiler's special call
/// names, and whatever the parser harvested from this unit's imports.
///
/// Split out so the analysis frontend (`crate::analysis`, ADR-0065) can reach
/// the same verdict without an `Interpreter`. Everything the *runtime* entry
/// point additionally consults is per-interpreter registry state, which is
/// empty in a freshly constructed one — so the two paths agree on any unit the
/// frontend sees, and the one list of static predicates lives here rather than
/// being duplicated and left to drift.
///
/// `if_imports` are the names only a conditional `use` imported: they do not
/// explain a call (see [`conditional`]).
fn known_without_an_interpreter(
    name: &str,
    declared: &HashSet<String>,
    if_imports: &HashSet<&str>,
    mode: ScanMode,
) -> bool {
    known_from_the_unit_alone(name, declared, mode) || imported_here(name, if_imports)
}

/// Whether `name` is a routine mutsu provides from its core: the names the
/// undeclared-routine check knows without a declaration, the experimental
/// `pack`/`unpack` included. Shared with the suggestion walk
/// (`setting_routine_names`), so the two agree on what the setting holds.
// Cost: O(e + c), e = the EVAL routine list, c = the special call names.
pub(crate) fn is_core_routine_name(name: &str) -> bool {
    Interpreter::is_builtin_function(name)
        || crate::runtime::builtins::is_mop_macro_function(name)
        || Interpreter::is_core_code_ref_function(name)
        || super::system_eval_names::EVAL_KNOWN_ROUTINE_NAMES.contains(&name)
        || COMPILER_SPECIAL_CALL_NAMES.contains(&name)
}

/// The part of [`known_without_an_interpreter`] that depends on the unit's
/// AST alone, so it can be recorded with the unit (ADR-12026 §2.1).
fn known_from_the_unit_alone(name: &str, declared: &HashSet<String>, mode: ScanMode) -> bool {
    // `pack` / `unpack` are experimental: undeclared unless the unit says
    // `use experimental :pack`, and a unit that does is not judged at all
    // (`use experimental` ends the check). An `EVAL` inherits its caller's
    // pragma, which the snippet cannot see, so it keeps them known (#13346).
    if mode == ScanMode::Mainline && matches!(name, "pack" | "unpack") {
        return declared.contains(name);
    }
    if is_prefix_call_word(name) {
        return declared.contains(name);
    }
    declared.contains(name)
        || Interpreter::is_builtin_function(name)
        || Interpreter::is_test_function_name(name)
        || super::system_eval_names::EVAL_KNOWN_ROUTINE_NAMES.contains(&name)
        || NATIVE_TYPE_NAMES.contains(&name)
        || COMPILER_SPECIAL_CALL_NAMES.contains(&name)
        || is_revision_routine(name)
        || operators::is_core_operator(name)
}

/// A statement prefix the compiler gets as a call of its name (`quietly EXPR`).
/// No core routine has the name, so `&quietly`, which a call written
/// `quietly(...)` goes through, is undeclared unless the program declares it
/// (#23324).
// Cost: O(1).
fn is_prefix_call_word(name: &str) -> bool {
    matches!(name, "quietly" | "sink" | "start")
}

/// A core routine of the language revision in force: `nano` is a 6.e term
/// (the parser builds its call only under 6.e).
// Cost: O(1).
fn is_revision_routine(name: &str) -> bool {
    name == "nano" && crate::parser::current_language_version_starts_with("6.e")
}

/// The part of [`known_without_an_interpreter`] that asks the parser's
/// import table, which is state at the moment of the check.
fn imported_here<S: std::borrow::Borrow<str> + Eq + std::hash::Hash>(
    name: &str,
    if_imports: &HashSet<S>,
) -> bool {
    // An exported sigilless `constant` (`my constant answer is export = 5`)
    // is a term, not a routine, but a bare use of it parses to the same
    // no-args call shape and is just as much explained by the import.
    (crate::parser::is_imported_function(name) || crate::parser::is_imported_value_term(name))
        && !if_imports.contains(name)
}

/// What the walker found: every call the static tables cannot explain, in
/// source order, plus the unit's own routine declarations for suggestions.
///
/// `None` means the unit must not be judged at all — it imports names the
/// walker cannot see through, so any verdict would risk a false positive.
struct Unexplained {
    calls: Vec<(String, i64)>,
    declared_routines: HashSet<String>,
    /// The slots holding the `:if` values of the unit's conditional `use`s.
    /// When there are any, a call is an error only if none of them loaded.
    condition_slots: Vec<String>,
    /// The unexplained mainline calls whose name the unit declares only
    /// inside routine bodies. An `our` one of those is already in the
    /// registry (#13091), but a bare call outside its body does not reach
    /// it (#13111), so the registry's routines do not explain these.
    body_scoped: HashSet<String>,
    /// The unit's top-level `use`s the parse loaded: the interpreter that
    /// loaded them says what they import (`Interpreter::loaded_use_imports`).
    loaded_uses: Vec<scan::LoadedUse>,
}

impl Unexplained {
    /// No call to judge.
    // Cost: O(1).
    fn nothing() -> Self {
        Unexplained {
            calls: Vec::new(),
            declared_routines: HashSet::new(),
            condition_slots: Vec::new(),
            body_scoped: HashSet::new(),
            loaded_uses: Vec::new(),
        }
    }
}

/// Whether a unit's imports cannot be seen before it runs: a `use` of a module
/// that may import routines or types, after a `use lib` that its module search
/// depends on. The unit's `use`s are pre-run only up to the first `use lib`
/// (`run_eval_hook_uses`), so whatever the later ones import is unknown to the
/// CHECK-time name checks, and judging any bareword would risk a false positive,
/// exactly as the mainline check gives up on a unit with such a `use`.
// Cost: O(s), s = statements of the unit.
pub(crate) fn imports_follow_use_lib(stmts: &[Stmt]) -> bool {
    let mut after_lib = false;
    for stmt in stmts {
        match stmt {
            _ if contains_use_lib(std::slice::from_ref(stmt)) => after_lib = true,
            Stmt::Use { module, .. } if after_lib && !conditional::imports_no_routines(module) => {
                return true;
            }
            _ => {}
        }
    }
    false
}

/// [`imports_follow_use_lib`] for a `use` inside a block, branch or routine
/// body after a `use lib` of the unit.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn nested_imports_follow_use_lib(stmts: &[Stmt]) -> bool {
    use crate::ast_visit::{Visit, walk_stmt};
    #[derive(Default)]
    struct Importing(bool);
    impl<'ast> Visit<'ast> for Importing {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if matches!(stmt, Stmt::Use { module, .. }
                if module != "lib" && !conditional::imports_no_routines(module))
            {
                self.0 = true;
            }
            if !self.0 {
                walk_stmt(self, stmt);
            }
        }
    }
    let Some(first) =
        stmts.iter().position(|stmt| contains_use_lib(std::slice::from_ref(stmt)))
    else {
        return false;
    };
    let mut importing = Importing::default();
    for stmt in stmts[first..].iter().filter(|stmt| !matches!(stmt, Stmt::Use { .. })) {
        importing.visit_stmt(stmt);
    }
    importing.0
}

/// Whether a `use lib` appears anywhere in the unit, nested blocks included.
/// A `use` that follows one imports from a path nothing has added yet when the
/// EVAL's pre-run looks at it, so the pre-run leaves such a unit to run in
/// position.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn contains_use_lib(stmts: &[Stmt]) -> bool {
    use crate::ast_visit::{Visit, walk_stmt};
    #[derive(Default)]
    struct UseLib(bool);
    impl<'ast> Visit<'ast> for UseLib {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if matches!(stmt, Stmt::Use { module, .. } if module == "lib") {
                self.0 = true;
            }
            if !self.0 {
                walk_stmt(self, stmt);
            }
        }
    }
    let mut found = UseLib::default();
    for stmt in stmts {
        found.visit_stmt(stmt);
    }
    found.0
}

/// The AST half of the mainline undeclared-routine check, recorded with a
/// precompiled unit (ADR-12026 §2.1): every call that the unit's own
/// declarations and the static tables leave unexplained. The parser's import
/// table and the registry are asked again on each load
/// ([`Interpreter::guards_for_recorded_calls`]), exactly as an unrecorded
/// check asks them.
#[derive(Debug, Clone, PartialEq, Eq, serde::Serialize, serde::Deserialize)]
pub(crate) struct RecordedCalls {
    calls: Vec<(String, i64)>,
    declared_routines: Vec<String>,
    condition_slots: Vec<String>,
    if_imports: Vec<String>,
    #[serde(default)]
    body_scoped: Vec<String>,
}

/// Record the mainline check's AST half for `stmts`, or `None` when the unit
/// is not judged at all.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn record_mainline_calls(stmts: &[Stmt]) -> Option<RecordedCalls> {
    let scan = scan_unit(stmts, ScanMode::Mainline);
    // A loaded `use` is judged by the interpreter that loaded it, which a
    // later load of the recorded unit does not have.
    if scan.bail || !scan.loaded_uses.is_empty() {
        return None;
    }
    let mut if_imports: Vec<String> = scan
        .conditional_uses
        .iter()
        .flat_map(|cu| cu.imports.iter().cloned())
        .collect();
    if_imports.sort();
    if_imports.dedup();
    let calls: Vec<(String, i64)> = scan
        .calls
        .into_iter()
        .filter(|(name, _)| !known_from_the_unit_alone(name, &scan.declared, ScanMode::Mainline))
        .collect();
    let mut body_scoped: Vec<String> = body_scoped_calls(&calls, &scan.body_routines)
        .into_iter()
        .collect();
    body_scoped.sort();
    let mut declared_routines: Vec<String> = scan.declared_routines.into_iter().collect();
    declared_routines.sort();
    Some(RecordedCalls {
        calls,
        declared_routines,
        condition_slots: scan
            .conditional_uses
            .into_iter()
            .map(|cu| cu.slot)
            .collect(),
        if_imports,
        body_scoped,
    })
}

impl RecordedCalls {
    /// The [`Unexplained`] a fresh scan would find now: the recorded calls
    /// minus those the parser's import table explains at this moment.
    // Cost: O(c), c = recorded calls.
    fn unexplained_now(&self) -> Unexplained {
        let if_imports: HashSet<&str> = self.if_imports.iter().map(String::as_str).collect();
        Unexplained {
            calls: self
                .calls
                .iter()
                .filter(|(name, _)| !imported_here(name, &if_imports))
                .cloned()
                .collect(),
            declared_routines: self.declared_routines.iter().cloned().collect(),
            condition_slots: self.condition_slots.clone(),
            body_scoped: self.body_scoped.iter().cloned().collect(),
            loaded_uses: Vec::new(),
        }
    }
}

/// The names of `calls` that the unit declares only in routine bodies.
// Cost: O(c), c = calls.
fn body_scoped_calls(calls: &[(String, i64)], body_routines: &HashSet<String>) -> HashSet<String> {
    calls
        .iter()
        .filter(|(name, _)| body_routines.contains(name))
        .map(|(name, _)| name.clone())
        .collect()
}

/// The variables the unit declares at its top level, with their sigils: rakudo
/// offers them for a routine nothing declares (`foo` for `$foo`, #24732). It
/// judges the names at the end of the unit, so one declared in a block is not
/// offered.
// Cost: O(n), n = the unit's top-level statements.
pub(super) fn unit_variables(stmts: &[Stmt]) -> HashSet<String> {
    crate::ast::scope_members(stmts)
        .filter_map(|stmt| match stmt {
            Stmt::VarDecl {
                name,
                marks,
                constant,
                ..
            } if !matches!(
                constant,
                Some(ConstantSigil::Term | ConstantSigil::Code)
            ) && !marks.sigilless_decl
                && marks.term == crate::ast::var_marks::TermMark::No
                && !name.starts_with('&') =>
            {
                Some(name)
            }
            _ => None,
        })
        .filter(|name| !crate::qualified::is_qualified_str(name))
        .filter_map(|name| {
            let bare = name.trim_start_matches(['$', '@', '%']);
            if !bare.starts_with(|c: char| c.is_alphabetic()) {
                None
            } else if bare.len() == name.len() {
                Some(format!("${name}"))
            } else {
                Some(name.clone())
            }
        })
        .collect()
}

/// The terms the unit declares at its top level: constants, sigilless
/// variables, enum keys and types. rakudo offers them like the variables.
// Cost: O(n), n = the unit's top-level statements and their enum keys.
pub(super) fn unit_terms(stmts: &[Stmt]) -> HashSet<String> {
    let mut terms = HashSet::new();
    for stmt in crate::ast::scope_members(stmts) {
        match stmt {
            Stmt::VarDecl {
                name,
                marks,
                constant,
                ..
            } if marks.sigilless_decl || matches!(
                constant,
                Some(ConstantSigil::Term | ConstantSigil::Code)
            ) =>
            {
                terms.insert(names::bare_name(name).to_string());
            }
            Stmt::EnumDecl { name, variants, .. } => {
                terms.insert(name.resolve());
                terms.extend(variants.iter().map(|(key, _)| key.clone()));
            }
            Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. }
            | Stmt::SubsetDecl { name, .. }
            | Stmt::Package { name, .. } => {
                terms.insert(name.resolve());
            }
            _ => {}
        }
    }
    terms.retain(|name| !name.is_empty() && !crate::qualified::is_qualified_str(name));
    terms
}

fn scan_unit(stmts: &[Stmt], mode: ScanMode) -> Scan<'_> {
    scan_unit_ordered(stmts, mode, false)
}

fn scan_unit_ordered(stmts: &[Stmt], mode: ScanMode, term_order: bool) -> Scan<'_> {
    let mut scan = Scan::new(stmts, mode == ScanMode::Eval, term_order);
    if scan.eval {
        scan.walk_unit(stmts);
    } else {
        for stmt in stmts {
            match conditional::conditional_use(stmt) {
                Some(cu) => scan.conditional_uses.push(cu),
                None => scan.walk_top_level(stmt),
            }
        }
    }
    scan.declare_block_params();
    scan.declared_routines.extend(unit_variables(stmts));
    scan.declared_routines.extend(unit_terms(stmts));
    scan.adopt_code_vars();
    scan.resolve_body_scoped_calls();
    scan.adopt_operator_vars();
    scan
}

// Cost: O(n), n = size of the unit's AST.
fn unexplained_calls(stmts: &[Stmt], mode: ScanMode) -> Option<Unexplained> {
    let scan = scan_unit(stmts, mode);
    if scan.bail {
        return None;
    }
    let if_imports: HashSet<&str> = scan
        .conditional_uses
        .iter()
        .flat_map(|cu| cu.imports.iter().map(String::as_str))
        .collect();
    let calls: Vec<(String, i64)> = scan
        .calls
        .into_iter()
        .filter(|(name, _)| !known_without_an_interpreter(name, &scan.declared, &if_imports, mode))
        .collect();
    // An `EVAL`'d snippet's caller may have a routine of the same name, which
    // only the registry knows about.
    let body_scoped = if mode == ScanMode::Mainline {
        body_scoped_calls(&calls, &scan.body_routines)
    } else {
        HashSet::new()
    };
    Some(Unexplained {
        body_scoped,
        calls,
        loaded_uses: scan.loaded_uses,
        declared_routines: scan.declared_routines,
        condition_slots: scan
            .conditional_uses
            .into_iter()
            .map(|cu| cu.slot)
            .collect(),
    })
}

/// Every name the unit declares anywhere — routines, variables (without
/// their sigil), parameters, types, enum keys, terms — collected scope-blind,
/// the same set the undeclared-routine check suppresses with (plus the
/// routines it scopes to their enclosing routine body). Reused by the
/// `EVAL` undeclared-name check so the two agree on what "declared" means.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn scope_blind_declared_names(stmts: &[Stmt]) -> HashSet<String> {
    let scan = scan_unit(stmts, ScanMode::Eval);
    let mut declared = scan.declared;
    declared.extend(scan.body_routines);
    declared.extend(scan.all_terms);
    declared
}

/// The CHECK-time undeclared-routine analysis, without constructing an
/// `Interpreter`.
///
/// This is what a language server calls (ADR-0065 S2). Running the ordinary
/// entry point against a *fresh* `Interpreter` would reach the same verdict —
/// its extra lookups are all registry state a new interpreter has none of — but
/// constructing one costs about 9 ms and retains roughly 7 KiB (measured on a
/// debug build, 2026-09-03, `tests/long_lived_parse.rs`), which a resident
/// process would pay on every keystroke. See
/// interpreter-new-is-expensive-and-retains-memory (#7572).
pub(crate) fn check_undeclared_routines_without_interpreter(
    stmts: &[Stmt],
) -> Result<(), RuntimeError> {
    // What a loaded module brings in is unknown here.
    check_terms_in_source_order(stmts, |_, _| true)?;
    check_begin_time_order(stmts)?;
    let Some(found) = unexplained_calls(stmts, ScanMode::Mainline) else {
        return Ok(());
    };
    // A verdict that depends on a BEGIN-time `:if` value is not reported, nor
    // one that depends on what a loaded `use` imports.
    if !found.condition_slots.is_empty() || !found.loaded_uses.is_empty() {
        return Ok(());
    }
    let Some((name, line)) = found.calls.first() else {
        return Ok(());
    };
    let suggestions = Interpreter::static_routine_suggestions(name, &found.declared_routines);
    Err(undeclared_routine_error(
        name,
        *line,
        suggestions,
    ))
}

/// A term used before its declaration (ADR-15760 Amendment 1, slice 1b):
/// `say x; my \x = 1`. Rakudo hoists routines only, so a sigilless variable,
/// a `constant` or an enum key is visible from its declaration on, in the
/// statement list that declares it and the lists nested in it; a bareword
/// naming one earlier is `Undeclared routine` unless something else explains
/// it. The ordinary check cannot see this: it runs on the phaser-reordered
/// tree, which has hoisted the declarations, so this one runs on the unit as
/// parsed. It judges the calls the unit's terms would have excused and
/// nothing else (the ordinary check reports the rest), and gives up exactly
/// where that check does.
///
/// `known` answers for the names that the loaded modules it is given bring in; a
/// unit that loads none is not asked, for its own enum keys may be registered by
/// now.
// Cost: O(n + c), n = size of the unit's AST, c = bareword calls.
pub(crate) fn check_terms_in_source_order(
    stmts: &[Stmt],
    known: impl Fn(&str, &[LoadedUse]) -> bool,
) -> Result<(), RuntimeError> {
    match premature_term_use(stmts, |name, uses| !uses.is_empty() && known(name, uses)) {
        Some(found) => Err(found.into_error()),
        None => Ok(()),
    }
}

/// The first bareword that names a term of the unit before the term's
/// declaration, and nothing else explains.
struct PrematureTerm {
    name: String,
    line: i64,
    declared_routines: HashSet<String>,
}

impl PrematureTerm {
    fn into_error(self) -> RuntimeError {
        let suggestions =
            Interpreter::static_routine_suggestions(&self.name, &self.declared_routines);
        undeclared_routine_error(&self.name, self.line, suggestions)
    }
}

/// Whether the core has a type or package `name`.
// Cost: O(n), n = length of the name.
fn is_core_package(name: &str) -> bool {
    name == "X" || name == "CompUnit" || crate::ast::core_named_type::is_core_type_name(name)
}

/// `known` is told which modules the unit loads.
// Cost: O(n + c), as `check_terms_in_source_order`.
fn premature_term_use(
    stmts: &[Stmt],
    known: impl Fn(&str, &[LoadedUse]) -> bool,
) -> Option<PrematureTerm> {
    let scan = scan_unit_ordered(stmts, ScanMode::Mainline, true);
    if scan.bail || scan.all_terms.is_empty() || !scan.conditional_uses.is_empty() {
        return None;
    }
    let none = HashSet::new();
    let (name, line) = scan.calls.iter().find(|(name, _)| {
        scan.all_terms.contains(name)
            && !scan.body_routines.contains(name)
            && !known_without_an_interpreter(name, &scan.declared, &none, ScanMode::Mainline)
            && !super::eval_name_scans::is_core_term(name)
            && !Interpreter::is_builtin_enum_variant(name)
            // `say X if my \X = 5` reads the core's `X`.
            && !is_core_package(name)
            && !known(name, &scan.loaded_uses)
    })?;
    Some(PrematureTerm {
        name: name.clone(),
        line: *line,
        declared_routines: scan.declared_routines,
    })
}

/// A routine a `BEGIN`-time expression uses before its declaration
/// ([`begin_order`]), judged like [`check_terms_in_source_order`] on the unit
/// as parsed.
// Cost: O(n + u), n = size of the unit's AST, u = the early uses.
pub(crate) fn check_begin_time_order(stmts: &[Stmt]) -> Result<(), RuntimeError> {
    early_begin_time_use(stmts, |_| false).map_or(Ok(()), |early| Err(early.error(None)))
}

/// The first early use whose name neither the core, an import nor `known`
/// explains.
// Cost: as `check_begin_time_order`, plus `known` per early use.
pub(crate) fn early_begin_time_use(
    stmts: &[Stmt],
    known: impl Fn(&str) -> bool,
) -> Option<EarlyUse> {
    let none = HashSet::new();
    let imports: HashSet<&str> = HashSet::new();
    begin_order::early_uses(stmts).into_iter().find(|early| {
        !known_without_an_interpreter(&early.name, &none, &imports, ScanMode::Mainline)
            && !known(&early.name)
    })
}

const NO_COMPILE_TIME_VALUE: &str = "Could not find a compile-time-value for lexical &";

/// The operator that `error`, made by `no_compile_time_value_error`, misses:
/// one nobody declares, which ends the compile also where code that a `BEGIN`
/// calls holds it.
// Cost: O(n), n = length of the message.
pub(crate) fn missing_operator(error: &RuntimeError) -> Option<&str> {
    let is_comp = error.exception.as_deref().is_some_and(|exception| {
        matches!(exception.view(), ValueView::Instance { class_name, .. }
            if class_name.as_str() == "X::Comp::AdHoc")
    });
    error
        .message
        .strip_prefix(NO_COMPILE_TIME_VALUE)
        .filter(|name| is_comp && operators::needs_declaration(name))
}

/// Rakudo's error for `&name` evaluated before the routine exists.
// Cost: O(n), n = length of the name.
pub(crate) fn no_compile_time_value_error(name: &str, line: i64) -> RuntimeError {
    let name = operators::written(name);
    let message = format!("{NO_COMPILE_TIME_VALUE}{name}");
    let mut attrs = ValueMap::default();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    attrs.insert("payload".to_string(), Value::str(message));
    attrs.insert("line".to_string(), Value::int(line));
    attrs.insert("is-compile-time".to_string(), Value::TRUE);
    let mut error = RuntimeError::typed("X::Comp::AdHoc", attrs);
    error.set_code(Some(RuntimeErrorCode::ParseGeneric));
    error.set_line(usize::try_from(line).ok());
    error
}

/// Rakudo's error for a precedence trait whose symbol no operator has.
// Cost: O(n), n = length of the name.
fn no_such_operator(name: &str, line: i64) -> RuntimeError {
    let symbol = format!("&{}", operators::written(name));
    let mut attrs = ValueMap::default();
    attrs.insert("message".to_string(), Value::str(format!("No such symbol '{symbol}'")));
    attrs.insert("symbol".to_string(), Value::str(symbol));
    let mut error = RuntimeError::typed("X::NoSuchSymbol", attrs);
    error.set_code(Some(RuntimeErrorCode::ParseGeneric));
    error.set_line(usize::try_from(line).ok());
    error
}

/// `error` as the compile reports it when the unit's BEGIN prologue raised it:
/// a call to a routine that does not exist (yet), `use lib f(); sub f { … }`,
/// is the compile's "Undeclared routine", not a run-time failure (#23108).
/// `running_line` is the line being run, for an error that carries none.
// Cost: O(n), n = length of the routine's name.
pub(crate) fn at_compile_time(error: RuntimeError, running_line: Option<u32>) -> RuntimeError {
    match undeclared_callee(&error) {
        Some(name) => {
            let line = error
                .line()
                .map(|line| line as i64)
                .or(running_line.map(i64::from))
                .unwrap_or(0);
            undeclared_routine_error(&name, line, Vec::new())
        }
        None => error,
    }
}

/// The routine `error` could not find when it was called, if that is what the
/// error is about.
// Cost: O(n), n = length of the name.
pub(crate) fn undeclared_callee(error: &RuntimeError) -> Option<String> {
    if !error.message.starts_with("Unknown function: ") {
        return None;
    }
    let ValueView::Instance {
        class_name,
        attributes,
        ..
    } = error.exception.as_deref()?.view()
    else {
        return None;
    };
    if class_name != crate::sym!("X::Undeclared::Symbols") {
        return None;
    }
    Some(attributes.as_map().get("symbol")?.to_string_value())
}

impl Interpreter {

    /// [`check_terms_in_source_order`] for an `EVAL`'d unit: a routine or a
    /// term the caller (or the registry) has under that name explains the
    /// bareword.
    // Cost: O(n + r), n = size of the unit's AST, r = cost of one registry lookup.
    pub(crate) fn check_eval_terms_in_source_order(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        let caller_has = |name: &str| {
            self.has_function(name)
                || self.has_multi_function_unindexed(name)
                || self.has_proto(name)
                || self.env().contains_key(&format!("&{name}"))
        };
        // A term around the `EVAL` is meant outside the scope of the unit's own.
        // A slang may have entered one of a block of the unit already, so the
        // env does not tell.
        let term_known = |name: &str| {
            self.enum_bare_value(name).is_some()
                || caller_has(name)
                || self.has_type(name)
                || self.has_our_term(name)
                || {
                    let key = crate::term_names::term_key(name);
                    self.eval_scope_names()
                        .iter()
                        .any(|scope| scope.names.binary_search(&key).is_ok())
                }
        };
        if let Some(found) = premature_term_use(stmts, |name, _| term_known(name)) {
            return Err(found.into_error());
        }
        early_begin_time_use(stmts, caller_has).map_or(Ok(()), |early| Err(early.error(None)))
    }

    /// Reject a mainline call to a routine that is declared nowhere in the
    /// unit, *before* execution starts (rakudo's CHECK-time
    /// X::Undeclared::Symbols). See the module doc for the conservativeness
    /// contract; returns Ok(()) whenever the unit imports unseen names.
    ///
    /// A verdict that depends on a conditional `use` is dropped: a caller that
    /// runs the unit's BEGIN prologue uses
    /// [`Self::check_undeclared_routines_with_guards`] instead.
    pub(crate) fn check_undeclared_routines_mainline(
        &self,
        stmts: &[Stmt],
    ) -> Result<(), RuntimeError> {
        self.check_undeclared_routines_with_guards(stmts)
            .map(|_| ())
    }

    /// The mainline check for a unit whose BEGIN prologue (ADR-0134) is in
    /// place. A call that only a conditional `use` could explain is returned
    /// as a guard statement, to be placed right after the prologue, which
    /// raises the error when none of the unit's conditional `use`s loaded
    /// (#10331).
    // Cost: O(n + c * r), n = size of the unit's AST, c = unexplained calls,
    // r = cost of one registry/env lookup.
    pub(crate) fn check_undeclared_routines_with_guards(
        &self,
        stmts: &[Stmt],
    ) -> Result<Vec<Stmt>, RuntimeError> {
        let mut guards = Vec::new();
        let magicals = super::eval_routine_magicals::routine_uses_outside_routine(stmts);
        self.judge_unexplained_calls(stmts, ScanMode::Mainline, &mut guards, &magicals)?;
        Ok(guards)
    }

    /// [`Self::check_undeclared_routines_with_guards`] for the program's own
    /// unit, whose undeclared bareword terms join its undeclared routines in
    /// one report, as rakudo's CHECK lists them (#20060).
    // Cost: O(n * l + c * r), the two checks' costs.
    pub(crate) fn check_undeclared_symbols_with_guards(
        &self,
        stmts: &[Stmt],
    ) -> Result<Vec<Stmt>, RuntimeError> {
        let mut terms = self.undeclared_terms_mainline(stmts);
        terms.extend(super::eval_routine_magicals::routine_uses_outside_routine(stmts));
        let mut guards = Vec::new();
        self.judge_unexplained_calls(stmts, ScanMode::Mainline, &mut guards, &terms)?;
        Ok(guards)
    }

    /// The undeclared-routine check for an `EVAL`'d unit (see [`ScanMode`]
    /// for how it differs from the mainline's), whose `use` statements have
    /// not run yet: a call `explained` accepts (a name the unit's `use`d
    /// modules declare, `use M :Tag; C`) is not judged.
    // Cost: O(n + c * r), n = size of the unit's AST, c = unexplained calls,
    // r = cost of one registry/env lookup.
    pub(crate) fn check_eval_unit_routines(
        &self,
        stmts: &[Stmt],
        explained: impl Fn(&str) -> bool,
    ) -> Result<(), RuntimeError> {
        let Some(mut found) = unexplained_calls(stmts, ScanMode::Eval) else {
            return Ok(());
        };
        found.calls.retain(|(name, _)| !explained(name));
        self.judge_found(&found, &mut Vec::new(), &[])
    }

    /// Whether `name`, which the unit declares as a term only elsewhere, comes
    /// with one of the modules it loads: a key of an enum, a type (`unit class
    /// C` is no export), or a type, constant or enum the module exports. It
    /// does when a module is not loaded, whose
    /// names nothing can tell.
    // Cost: as `loaded_use_imports`.
    pub(crate) fn loaded_uses_bring(&self, name: &str, uses: &[LoadedUse]) -> bool {
        self.module.module_toplevel.enum_keys.read().contains_name(name)
            || self.has_type(name)
            || self
                .loaded_use_imports(uses)
                .is_none_or(|imports| imports.contains(name))
    }

    // Cost: O(n + c * r), as `check_eval_unit_routines`.
    fn judge_unexplained_calls(
        &self,
        stmts: &[Stmt],
        mode: ScanMode,
        guards: &mut Vec<Stmt>,
        terms: &[(String, i64)],
    ) -> Result<(), RuntimeError> {
        let Some(found) = unexplained_calls(stmts, mode) else {
            if terms.is_empty() {
                return Ok(());
            }
            let mut own = unit_variables(stmts);
            own.extend(unit_terms(stmts));
            return Err(undeclared_routines_report(
                terms
                    .iter()
                    .map(|(name, line)| self.types.undeclared_term_entry(name, *line, &own))
                    .collect(),
            ));
        };
        let mut found = found;
        if !found.loaded_uses.is_empty() {
            // A `use` whose module is not loaded now imports what nothing
            // can tell yet: the unit is not judged, as before #21406.
            let Some(explained) = self.loaded_use_imports(&found.loaded_uses) else {
                return self.judge_found(&Unexplained::nothing(), guards, terms);
            };
            // A key of an enum that a loaded module declares may come with its
            // type; which module it is of is not asked.
            let enum_keys = self.module.module_toplevel.enum_keys.read();
            found.calls.retain(|(name, _)| {
                !explained.contains(name) && !enum_keys.contains_name(name)
            });
        }
        self.judge_found(&found, guards, terms)
    }

    /// Every bare name the loaded `use`s import: the routines the loaded
    /// unit named (`Stmt::Use::imports`), the sigilless symbols (constants,
    /// enum values, types) its export stashes give under the `use`'s tags,
    /// and the keys of the maps its `sub EXPORT` returned for the statement.
    /// `None` when one of the modules is not loaded, so what it imports is
    /// unknown (#21406).
    // Cost: O(u * (i + v + k)), u = the uses, i = their imports, v = each
    // module's exported symbols, k = the keys of its hook maps; a `Test::*`
    // module adds one walk of the repository chain.
    fn loaded_use_imports(&self, uses: &[LoadedUse]) -> Option<HashSet<String>> {
        let mut names = HashSet::new();
        for used in uses {
            // A missing `Test::*` helper is warned about and then counts as
            // loaded (`use_module_with_tags_inner`), whatever it would have
            // brought in.
            if used.module.starts_with("Test::")
                && self.resolve_module_source(&used.module).is_none()
            {
                return None;
            }
            names.extend(used.imports.iter().cloned());
            names.extend(self.loaded_module_export_terms(&used.module, &used.tags)?);
            let (bare, _) = Self::split_dist_selectors(&used.module);
            for key in self.parse_time_hook_keys(bare, used.site) {
                let name = key.trim_start_matches(['$', '@', '%', '&', '\\']);
                names.insert(name.to_string());
            }
        }
        Some(names)
    }

    /// [`Self::check_undeclared_routines_with_guards`] for a unit whose AST
    /// half was recorded ([`record_mainline_calls`]).
    // Cost: O(c * r), c = recorded calls, r = cost of one registry/env lookup.
    pub(crate) fn guards_for_recorded_calls(
        &self,
        recorded: Option<&RecordedCalls>,
    ) -> Result<Vec<Stmt>, RuntimeError> {
        let mut guards = Vec::new();
        if let Some(recorded) = recorded {
            self.judge_found(&recorded.unexplained_now(), &mut guards, &[])?;
        }
        Ok(guards)
    }

    /// Whether the call `name` resolves to something in scope (the checks shared by
    /// the mainline guard and the `EVAL` listing).
    // Cost: O(1) registry/env probes.
    fn call_resolves_in_scope(&self, name: &str, found: &Unexplained) -> bool {
        // Everything beyond the static tables is per-interpreter registry
        // state, which is why the analysis frontend can skip it entirely.
        let registered = !found.body_scoped.contains(name)
            && (self.has_function(name)
                || self.has_multi_function_unindexed(name)
                || self.has_proto(name)
                || self.resolve_token_defs(name).is_some());
        if registered
            // A routine an enclosing block's `use` bound lexically
            // (ADR-8751): an `EVAL` in that block calls it.
            || self.lexically_imported_routine(name)
            || self.env().contains_key(&format!("&{}", name))
            || self.env_holds_term(name, &found.declared_routines)
            || !found.declared_routines.contains(&format!("${name}")) && self.has_our_term(name)
            // A sigilless constant in scope: an `EVAL` of a bare term
            // (`EVAL 'indiana-pi'` for a `--> indiana-pi` return value).
            || self.term_binding(name).is_some()
            // An enum key (`enum E <aa bb>; EVAL 'aa'`, #11818) -- a
            // module's own key only where that module is merged
            // (ADR-11136), like its classes.
            || (self.enum_bare_value(name).is_some() && !self.module_name_hidden_here(name))
            || self.types.registry().classes.contains_key(name)
            || self.lexical_type_beside_variable(name)
            || self.types.registry().roles.contains_key(name)
            || self.types.registry().subsets.contains_key(name)
            || self.types.registry().enum_types.contains_key(name)
            // A variant of a core enum (`Same`) is a term in every scope.
            || Self::is_builtin_enum_variant(name)
            // A capitalised callee (only judged in `EVAL`) is a coercion
            // when a type of that name exists, and a core term (`IterationEnd`)
            // is not a routine call at all.
            // A parameterized type used as an invocant (`array[uint8].new`)
            // is a type, whatever the case of its base.
            || name.split_once('[').is_some_and(|(base, _)| {
                base == "array" || self.has_type(base) || Self::is_builtin_type(base)
            })
            || (name.starts_with(|c: char| c.is_ascii_uppercase())
                && (self.has_type(name)
                    || self.types.has_class(name)
                    || Self::is_builtin_type(name)
                    || Self::is_pseudo_package_name(name)
                    || super::eval_name_scans::is_core_class_registered_on_use(name)
                    || super::eval_name_scans::is_core_term(name)))
        {
            return true;
        }
        false
    }

    /// Every call of an `EVAL` unit that resolves to nothing, by name and line.
    // Cost: O(n + c * r), as `check_eval_unit_routines`.
    pub(crate) fn undeclared_eval_calls(
        &self,
        stmts: &[Stmt],
        explained: impl Fn(&str) -> bool,
    ) -> Vec<(String, i64)> {
        let Some(mut found) = unexplained_calls(stmts, ScanMode::Eval) else {
            return Vec::new();
        };
        found.calls.retain(|(name, _)| !explained(name));
        found
            .calls
            .iter()
            .filter(|(name, _)| !self.call_resolves_in_scope(name, &found))
            .cloned()
            .collect()
    }

    // Cost: O(c * r), as `guards_for_recorded_calls`.
    //
    // `terms` are the unit's undeclared bareword terms, reported in the same
    // list as its undeclared routines (#20060). A term needs no guard: no
    // conditional `use` explains it (the term check bails on unseen imports),
    // so it is reported at once, alone if a routine waits on a condition.
    fn judge_found(
        &self,
        found: &Unexplained,
        guards: &mut Vec<Stmt>,
        terms: &[(String, i64)],
    ) -> Result<(), RuntimeError> {
        let mut guarded: HashSet<&str> = HashSet::new();
        // Without conditions every undeclared routine is reported at once, as
        // rakudo's CHECK does: one line per name, at its last use.
        let mut undeclared: Vec<(&str, i64, Vec<String>)> = Vec::new();
        for (name, line) in &found.calls {
            if self.call_resolves_in_scope(name, found) {
                continue;
            }
            if found.condition_slots.is_empty()
                && let Some(seen) = undeclared.iter_mut().find(|(n, ..)| n == name)
            {
                seen.1 = *line;
                continue;
            }
            // Rakudo suggests the unit's own routines, not just core ones:
            // `sub greeting {}; greetng()` answers "Did you mean 'greeting'?".
            // The interpreter's registry does not hold them at this point for
            // every declaration form, and the walker has already collected
            // them, so pass them along as extra candidates.
            let suggestions = self.types.suggest_routine_names_including(name, &found.declared_routines);
            if found.condition_slots.is_empty() {
                undeclared.push((name, *line, suggestions));
                continue;
            }
            if !guarded.insert(name) {
                continue;
            }
            // Rakudo reports the first undeclared routine; so does the first
            // guard that fires.
            let call = UndeclaredRoutineCall {
                name: name.clone(),
                line: *line,
                suggestions,
            };
            guards.push(conditional::guard(call, &found.condition_slots));
        }
        let terms = terms
            .iter()
            .map(|(name, line)| {
                self.types.undeclared_term_entry(name, *line, &found.declared_routines)
            });
        let entries: Vec<(String, i64, Vec<String>)> = if found.condition_slots.is_empty() {
            undeclared
                .into_iter()
                .map(|(name, line, suggestions)| (name.to_string(), line, suggestions))
                .chain(terms)
                .collect()
        } else {
            terms.collect()
        };
        if entries.is_empty() {
            return Ok(());
        }
        Err(undeclared_routines_report(entries))
    }


}

/// Build the X::Undeclared::Symbols error for an undeclared routine call,
/// rakudo-style: `Undeclared routine:\n    <name> used at line <N>` plus
/// `. Did you mean '<s>'?` when there are suggestions. Marked as a
/// compile-time error (ParseGeneric + line) so the CLI renders it as
/// `===SORRY!=== Error while compiling ...`.
pub(crate) fn undeclared_routine_error(
    name: &str,
    line: i64,
    suggestions: Vec<String>,
) -> RuntimeError {
    undeclared_routines_report(vec![(name.to_string(), line, suggestions)])
}

/// rakudo's report of undeclared routines: `Undeclared routine:` for one
/// name, `Undeclared routines:` for several, sorted by name, and the
/// error's `.line` that of the first name. An undeclared bareword term is in
/// the same list, because rakudo compiles `Foo` and `Foo.new` as a call
/// of a routine named `Foo` (#20060). A name used more than once is
/// reported at its last use. Each entry carries the suggestions for its
/// name: routine names for a lowercase one, type names for one that may
/// be a type. `entries` must not be empty.
// Cost: O(u^2 + u log u + m), u = the entries, m = chars of the message.
pub(crate) fn undeclared_routines_report(entries: Vec<(String, i64, Vec<String>)>) -> RuntimeError {
    let mut undeclared: Vec<(String, i64, Vec<String>)> = Vec::with_capacity(entries.len());
    for (name, line, suggestions) in entries {
        match undeclared.iter_mut().find(|(n, ..)| *n == name) {
            Some(seen) => seen.1 = line,
            None => undeclared.push((name, line, suggestions)),
        }
    }
    undeclared.sort_by(|a, b| a.0.cmp(&b.0));
    // rakudo suggests routines for a name that reads as one (`&f`, or one
    // that sorts at or after `a`) and prints them in the report. Any other
    // name may be a misspelled type: its type suggestions go to
    // `type_suggestion` only, and the report shows none.
    let routine_like = |name: &str| name.starts_with('&') || name >= "a";
    let lines: Vec<String> = undeclared
        .iter()
        .map(|(name, line, suggestions)| {
            let mut entry = format!("    {} used at line {line}", operators::written(name));
            if routine_like(name) && !suggestions.is_empty() {
                let suggestions: Vec<_> = suggestions.iter().map(|s| operators::written(s)).collect();
                entry.push_str(&format!(". Did you mean '{}'?", suggestions.join("', '")));
            }
            entry
        })
        .collect();
    let heading = if undeclared.len() == 1 {
        "Undeclared routine:"
    } else {
        "Undeclared routines:"
    };
    // rakudo's attributes: every name in `unk_routines` with the line of
    // its use, its suggestions under `routine_suggestion` or
    // `type_suggestion`, and the type hashes empty (#20069).
    let mut unk_routines = ValueMap::default();
    let mut routine_suggestion = ValueMap::default();
    let mut type_suggestion = ValueMap::default();
    for (name, line, suggestions) in &undeclared {
        unk_routines.insert(name.clone(), Value::array(vec![Value::int(*line)]));
        let list = Value::array(suggestions.iter().cloned().map(Value::str).collect());
        if routine_like(name) {
            routine_suggestion.insert(name.clone(), list);
        } else {
            type_suggestion.insert(name.clone(), list);
        }
    }
    let (first, first_line, first_suggestions) = &undeclared[0];
    let mut attrs = ValueMap::default();
    attrs.insert(
        "message".to_string(),
        Value::str(format!("{heading}\n{}", lines.join("\n"))),
    );
    attrs.insert("symbol".to_string(), Value::str(first.clone()));
    attrs.insert("unk_routines".to_string(), Value::hash(unk_routines));
    attrs.insert("routine_suggestion".to_string(), Value::hash(routine_suggestion));
    attrs.insert("type_suggestion".to_string(), Value::hash(type_suggestion));
    attrs.insert("unk_types".to_string(), Value::hash(ValueMap::default()));
    attrs.insert("post_types".to_string(), Value::hash(ValueMap::default()));
    // mutsu's flat list of the first name's suggestions, which some
    // callers read directly.
    attrs.insert(
        "suggestions".to_string(),
        Value::array(first_suggestions.iter().cloned().map(Value::str).collect()),
    );
    let mut err = RuntimeError::typed("X::Undeclared::Symbols", attrs);
    err.set_code(Some(RuntimeErrorCode::ParseGeneric));
    if *first_line > 0 {
        err.set_line(Some(*first_line as usize));
    }
    err
}


impl crate::runtime::type_state::TypeState {
    /// The report entry of an undeclared bareword term: a name that reads as a
    /// routine carries the routine names close to it, and one that may be a
    /// misspelled type the type names, as rakudo's `routine_suggestion` and
    /// `type_suggestion` do (#20060, #20056).
    /// `own` holds the names of the unit around it, as
    /// `suggest_routine_names_including` takes them.
    // Cost: the cost of `suggest_routine_names` or `suggest_type_names`.
    pub(crate) fn undeclared_term_entry(
        &self,
        name: &str,
        line: i64,
        own: &HashSet<String>,
    ) -> (String, i64, Vec<String>) {
        let suggestions = if name.starts_with('&') || name >= "a" {
            self.suggest_routine_names_including(name, own)
        } else {
            self.suggest_type_names(name)
        };
        (name.to_string(), line, suggestions)
    }
}

#[cfg(test)]
mod tests {
    use super::check_undeclared_routines_without_interpreter as check;

    fn parse(src: &str) -> Vec<crate::ast::Stmt> {
        crate::parser::parse_program(src).expect("parse").0
    }

    #[test]
    fn an_attribute_does_not_declare_a_routine() {
        assert!(check(&parse("class C { has $.foo; method m { foo() } }")).is_err());
        assert!(check(&parse("class C { has $.foo; method m { $.foo } }")).is_ok());
    }

    #[test]
    fn a_term_is_visible_from_its_declaration_on() {
        assert!(check(&parse("say x; my \\x = 1")).is_err());
        assert!(check(&parse("say x; constant x = 1")).is_err());
        assert!(check(&parse("say x; enum E <x y>")).is_err());
        assert!(check(&parse("{ my \\x = 1 }; say x")).is_err());
        assert!(check(&parse("my \\x = 1; { say x }")).is_ok());
        assert!(check(&parse("say x; sub x { 1 }")).is_ok());
        assert!(check(&parse("say pi; constant pi = 3")).is_ok());
    }

    #[test]
    fn a_call_in_a_compound_assignment_is_found() {
        assert!(check(&parse("my $x = 1; $x += nosuch()")).is_err());
        assert!(check(&parse("sub there { 1 }; my $x = 1; $x += there()")).is_ok());
    }
}
