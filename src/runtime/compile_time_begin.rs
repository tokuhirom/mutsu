//! The interpreter's side of a parse-time `BEGIN` (ADR-17558 slice 5): a
//! statement-form `BEGIN` of the program's or an `EVAL` unit's top level runs when the parser
//! reaches it, in the interpreter that will run the program, interleaved with
//! the parse-time `use` loads in source order, as on rakudo.
//!
//! It runs there only when that is unobservable apart from the order: its body
//! reaches nothing of the unit, which has no frame yet
//! (`begin_prologue::begin_body_is_closed`). Any other `BEGIN` keeps its place
//! in the unit's BEGIN-time prologue (ADR-0134), and so does every compile-time
//! effect after it, a `use` included (ADR-17558 §7.1's transitional rule).

use crate::value::LiteralValueExt;
use super::*;
use crate::compile_time_loader::BeginOutcome;


thread_local! {
    /// The kind of the innermost parse with a loader on this thread: only the
    /// program's, `EVAL`'s and a `Str.AST` unit's unit-level `BEGIN`s run at parse time
    /// for now.
    static PARSE_KIND: std::cell::Cell<Option<ParseKind>> = const { std::cell::Cell::new(None) };
    /// Whether the innermost parse with a loader on this thread is a
    /// `Str.AST` unit's (ADR-18342 D1): its unit-level `BEGIN`s run at parse
    /// time too, and the tree keeps each one, marked as run (D3).
    static AST_UNIT_PARSE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// Number of the EVAL unit's leading BEGINs the loader has already run.
    /// A partial reparse after a syntax error must not run them again.
    static EVAL_BEGIN_RUNS: std::cell::Cell<usize> = const { std::cell::Cell::new(0) };
}

/// The kind of a parse with a loader: what its parse-time effects reach.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(crate) enum ParseKind {
    /// The program's own unit (`run`, `-c`).
    Program,
    /// A module's own compile.
    Module,
    /// An `EVAL`'s code.
    Eval,
    /// A `Str.AST` unit (ADR-18342).
    AstUnit,
}

/// Run `parse` with [`PARSE_KIND`] set to `kind`, restoring it after. It is
/// not a `Str.AST` unit's parse (a module the unit loads is compiled as
/// itself).
// Cost: O(1) besides `parse`.
pub(crate) fn with_parse_kind<T>(kind: ParseKind, parse: impl FnOnce() -> T) -> T {
    let saved = PARSE_KIND.with(|cell| cell.replace(Some(kind)));
    let saved_ast = AST_UNIT_PARSE.with(|flag| flag.replace(false));
    let saved_eval_runs = EVAL_BEGIN_RUNS.with(|cell| cell.replace(0));
    let result = parse();
    EVAL_BEGIN_RUNS.with(|cell| cell.set(saved_eval_runs));
    AST_UNIT_PARSE.with(|flag| flag.set(saved_ast));
    PARSE_KIND.with(|cell| cell.set(saved));
    result
}

/// Run `parse`, a `Str.AST` unit's parse, with [`AST_UNIT_PARSE`] set.
// Cost: O(1) besides `parse`.
pub(crate) fn with_ast_unit_parse<T>(parse: impl FnOnce() -> T) -> T {
    let saved = PARSE_KIND.with(|cell| cell.replace(Some(ParseKind::AstUnit)));
    let saved_ast = AST_UNIT_PARSE.with(|flag| flag.replace(true));
    let result = parse();
    AST_UNIT_PARSE.with(|flag| flag.set(saved_ast));
    PARSE_KIND.with(|cell| cell.set(saved));
    result
}

/// Whether the parse in progress is a `Str.AST` unit's (see
/// [`AST_UNIT_PARSE`]).
// Cost: O(1).
pub(crate) fn is_ast_unit_parse() -> bool {
    AST_UNIT_PARSE.with(std::cell::Cell::get)
}

/// The kind of the parse in progress.
// Cost: O(1).
pub(crate) fn parse_kind() -> Option<ParseKind> {
    PARSE_KIND.with(std::cell::Cell::get)
}

/// Whether the parse in progress is the program's own unit (see
/// [`parse_kind`]).
// Cost: O(1).
pub(crate) fn is_program_parse() -> bool {
    parse_kind() == Some(ParseKind::Program)
}

/// Whether the parse in progress is a unit's own compile -- the program's or a
/// module's -- whose top-level `BEGIN`s run at its parse (ADR-21056 M1).
// Cost: O(1).
pub(crate) fn is_unit_own_parse() -> bool {
    matches!(parse_kind(), Some(ParseKind::Program | ParseKind::Module))
}

// Cost: O(1).
pub(crate) fn is_eval_parse() -> bool {
    parse_kind() == Some(ParseKind::Eval)
}

// Cost: O(1).
pub(crate) fn eval_begin_runs() -> usize {
    EVAL_BEGIN_RUNS.with(std::cell::Cell::get)
}

/// Decline a `BEGIN`, naming why under `MUTSU_TRACE=begin`: the measurement
/// ADR-20166 §2.4's close condition reads.
// Cost: O(1) unless tracing.
fn not_taken(why: impl std::fmt::Display) -> BeginOutcome {
    crate::trace::trace_log!("begin", "the loader declines it: {why}");
    BeginOutcome::NotTaken
}

impl Interpreter {
    /// Run a unit-level statement-form `BEGIN` the parser just finished, if
    /// the parse is the program's, an `EVAL` unit's, or a `Str.AST` unit's,
    /// and the body reaches nothing of the unit
    /// but core names, the routines the unit's parse-time `use`s import and
    /// its plain top-level `my` variables (`unit`). The imports it needs run
    /// first, as the prologue would have run them ahead of it; the variables
    /// are parse-time copies, whose values it leaves are handed back for the
    /// prologue to write into the unit's own (ADR-17558 §7.17).
    // Cost: O(n + u * i + v) for the analysis, n = size of the phaser's body,
    // u = `uses`, i = names each imports, v = the unit's variables; the
    // phaser's own run otherwise.
    pub(crate) fn run_parse_time_begin(
        &mut self,
        begin: &Stmt,
        unit: &crate::compile_time_loader::UnitAtParse<'_>,
    ) -> BeginOutcome {
        let entered = crate::ast::prefix_phaser_decls::begin_enters_first(begin);
        let begin = entered.as_ref().unwrap_or(begin);
        if !is_unit_own_parse() && !is_ast_unit_parse() && !is_eval_parse() {
            return BeginOutcome::NotTaken;
        }
        // A module's `BEGIN` runs at its parse whatever its effects
        // (ADR-21056 A2); one in a block or a routine as its top-level one
        // does (§3 step 2). One with an effect a cache hit would not replay
        // (`module_begin_effects`) keeps its body as written beside its
        // replay, which a compile from the cached tree runs again.
        let replay_unsafe = parse_kind() == Some(ParseKind::Module)
            && !matches!(begin, Stmt::Phaser { body, .. }
                if super::module_begin_effects::module_begin_effects_replay(body));
        // Its replay alone stands where it was when it is no statement-form
        // or value-form phaser (a `will begin`, a trait's application), or
        // declares in a shape the loader does not replay (in a nested scope,
        // one `my $x` only): no form there also keeps the body. A
        // `BEGIN my $x = EXPR` keeps both: the declaration as written, and
        // the declaration holding what the run left; a value-form one, the
        // phaser as written and its replay.
        // TODO: keep both forms for those too.
        if replay_unsafe
            && ((!unit.wants_value && !unit.both_forms)
                || (crate::runtime::compile_time_begin_pad::begin_declares_one_var(begin)
                    && crate::runtime::compile_time_begin_pad::begin_declared_vars(begin, true).is_empty())
                || (unit.nested
                    && !crate::runtime::compile_time_begin_pad::begin_declares_one_var(begin)
                    && !crate::runtime::compile_time_begin_pad::begin_declared_vars(begin, true).is_empty()))
        {
            return not_taken("a module's replay-unsafe BEGIN declares or gives a value");
        }
        let nested = unit.nested;
        // An `EVAL` unit's nested one reaches what a `Str.AST` unit's does:
        // the variables of the scopes around it, through parse-time copies,
        // and the caller's, by name (ADR-18342 amendment 1).
        // The program's nested one (in a routine, a block, a package body)
        // reaches only the unit's own variables that no enclosing scope
        // shadows, through their unit-pad containers; its replay, a `BEGIN`
        // where it stood, is lifted to the unit's prologue (ADR-20166).
        let program_nested = nested && !is_ast_unit_parse() && !is_eval_parse();
        // The tokens of the scopes around a program's nested one are declared
        // again at the head of its body: a regex of the body may call one as
        // a subrule (#20166). The run's registration is taken out after it.
        // So are the lexical pragmas of those scopes (`use fatal`), which
        // apply to the body as they apply to the rest of their scope.
        let token_begin = program_nested
            .then(|| crate::runtime::compile_time_begin_tokens::begin_with_scope_tokens(begin, unit.scope_pragmas, unit.scope_tokens))
            .flatten();
        // One the pragmas cannot be repeated ahead of: an expression-form
        // `BEGIN`, or a bare one that declares into its scope, whose
        // declaration a block around it would hide.
        if !unit.scope_pragmas.is_empty()
            && (token_begin.is_none()
                || matches!(begin, Stmt::Phaser { bare: true, body, .. }
                    if body.iter().any(|stmt| matches!(stmt, Stmt::VarDecl { .. }))))
        {
            return not_taken("a pragma of its scope cannot be repeated ahead of it");
        }
        let redeclared_tokens = if token_begin.is_some() {
            crate::runtime::compile_time_begin_tokens::redeclared_scope_tokens(unit.scope_tokens)
        } else {
            Vec::new()
        };
        let uses = unit.uses;
        let imports_name = |use_stmt: &Stmt, name: &str| {
            matches!(use_stmt, Stmt::Use { imports, .. } if imports.iter().any(|i| i == name))
        };
        let imported = |name: &str| uses.iter().any(|u| imports_name(u, name));
        // `BEGIN my $x = EXPR` declares `$x` in the unit (ADR-18342 D5): it
        // runs as `BEGIN { $x = EXPR }` over a unit variable `$x`, and what it
        // leaves is that variable's value. So does `BEGIN my ($a, @b) = EXPR`
        // for each of its variables.
        // A program's nested one declares into its own scope, not the unit's:
        // the variable is new there, so it starts plain and reaches nothing
        // of the scopes around it (ADR-20414). A `Str.AST` unit's nested one
        // waits.
        let declares = if nested && (!program_nested || unit.wants_value || !crate::runtime::compile_time_begin_pad::begin_declares_one_var(begin)) {
            Vec::new()
        } else {
            crate::runtime::compile_time_begin_pad::begin_declared_vars(begin, is_unit_own_parse())
        };
        // A `Str.AST` unit lowers its declaration through RakuAST, whose
        // shape the code element's alias does not reach: such a `BEGIN`
        // waits for that unit's own prologue.
        // TODO: alias the element in the RakuAST-lowered shape too, so a
        // `.AST` unit's declaring BEGIN of a code variable runs at parse time.
        if is_ast_unit_parse() && declares.iter().any(|name| name.starts_with('&')) {
            return not_taken("a Str.AST unit declares a code variable");
        }
        // A typed one (`BEGIN my Int $x = EXPR`) starts from its typed
        // container, which checks what `EXPR` gives as the declaration does.
        let declared_type = if declares.is_empty() {
            None
        } else {
            crate::runtime::compile_time_begin_pad::begin_declared_type(begin)
        };
        // The names the run assigns them under (a code element's alias).
        let declares_run: Vec<String> = declares.iter().map(|name| crate::runtime::compile_time_begin_pad::declared_run_name(name)).collect();
        // A nested one reaches the plain `my` variables of the scopes around
        // it, by the parser's table (ADR-18342 amendment 1): a parse-time
        // copy, whose value its ran mark replays as a `BEGIN` where it stood,
        // which the unit's lowering makes the variable's static value
        // (ADR-0134). A parameter or a variable that is not plain keeps it in
        // the tree.
        let scope_var = |name: &str| {
            unit.scope_vars
                .iter()
                .find(|(var, _)| var == name)
                .map(|(_, reach)| reach)
        };
        let unit_var = |name: &str| {
            // A variable of a block, routine or package body around it (an
            // inner name) is reached through a parse-time copy, whose value
            // the replay where it stood makes the variable's static value
            // (ADR-20414; ADR-18342 amendment 1 for a `Str.AST` unit).
            if program_nested {
                if declares_run.iter().any(|var| var == name) {
                    return true;
                }
                if unit.inner_names.iter().any(|inner| inner == name) {
                    // A parameter holds its type object at BEGIN time; what
                    // the run writes to it is dropped (the call binds it). A
                    // typed `&` one holds a parameterized `Callable`.
                    return matches!(
                        scope_var(name),
                        Some(
                            crate::parser::ScopeVarReach::Plain(_)
                                | crate::parser::ScopeVarReach::Typed(..)
                                | crate::parser::ScopeVarReach::Defaulted(..)
                                | crate::parser::ScopeVarReach::Constant(_)
                                | crate::parser::ScopeVarReach::Param(_)
                        )
                    );
                }
                return unit.vars.iter().any(|(var, _)| var == name);
            }
            if nested {
                return matches!(
                    scope_var(name),
                    Some(
                        crate::parser::ScopeVarReach::Plain(_)
                            | crate::parser::ScopeVarReach::Typed(..)
                            | crate::parser::ScopeVarReach::Defaulted(..)
                            | crate::parser::ScopeVarReach::Param(_)
                    )
                );
            }
            unit.vars.iter().any(|(var, _)| var == name) || declares_run.iter().any(|var| var == name)
        };
        // A `Str.AST` unit's outer scope is the scope that called `.AST`
        // (ADR-18342 D2): its routines and variables, by name in the env the
        // call runs in. The program's unit has none.
        let ast_unit = is_ast_unit_parse();
        let caller_unit = ast_unit || is_eval_parse();
        let caller = |name: &str| {
            caller_unit
                && (self.env.get(name).is_some()
                    || self.caller_local_slot(name).is_some()
                    || self.env.get(&format!("&{name}")).is_some()
                    || self.has_function(name))
        };
        // A nested `BEGIN` reaches a caller variable the scopes around it do
        // not declare or bind (the parser's table), when the name is an
        // ordinary one: an implicit `$_`, `$/` or placeholder is the block's
        // own. (One the unit declares at its top level is checked below,
        // against the parser's state.)
        let caller_var = |name: &str| {
            (!nested || (scope_var(name).is_none() && crate::runtime::compile_time_begin_pad::ordinary_var_name(name)))
                && (self.env.get(name).is_some() || self.caller_local_slot(name).is_some())
        };
        // A routine, package or term a scope around a program's nested one
        // binds is that scope's, not the unit's top-level one (ADR-20414).
        let inner_symbol = |name: &str| unit.inner_symbols.iter().any(|inner| inner == name);
        // A routine the program's top level declared ahead of the `BEGIN`,
        // which the loader installs before running it (ADR-20166 slice 4).
        let unit_sub = |name: &str| {
            (!nested || program_nested)
                && is_unit_own_parse()
                && !inner_symbol(name)
                && unit.subs.iter().any(|(known, _)| known.as_str() == name)
        };
        // A `sub` of a scope around a program's nested one, the innermost
        // binding of its name: installed for the run only (#20166).
        let scope_sub = |name: &str| {
            program_nested
                .then(|| unit.scope_subs.iter().find(|(known, _, _)| known == name))
                .flatten()
                .map(|(_, decl, visible)| (decl, visible))
        };
        let scope_sub_decl = |name: &str| scope_sub(name).map(|(decl, _)| decl);
        // A `multi` family of the scopes around a program's nested one, or of
        // the program's top level, installed for the run only too
        // (ADR-20414). One no `proto` closes is open to the core routine of
        // its name the same way at parse time as in the unit's run: a call
        // (or the VM's operator) dispatches over the installed candidates
        // before the core routine.
        let scope_family = |name: &str| {
            (program_nested || (!nested && is_unit_own_parse()))
                .then(|| unit.scope_multis.iter().find(|(known, _, _)| known == name))
                .flatten()
                .map(|(_, members, _)| members)
        };
        let body_sub =
            |name: &str| scope_sub_decl(name).is_some() || scope_family(name).is_some() || unit_sub(name);
        // What a unit routine it calls reaches: the unit's top-level
        // variables, never those of the scopes around a nested `BEGIN`.
        let sub_unit_var = |name: &str| {
            if program_nested {
                unit.vars.iter().any(|(var, _)| var == name)
            } else {
                unit_var(name)
            }
        };
        // A package the program's parse composed ahead of it, which the unit
        // adopts (ADR-19959 §2.1, #20243).
        // So is the stub package of a statically named `require` the unit
        // made ahead of it, which the run binds (ADR-20414 A2).
        // The packages whose bodies are being parsed, by each name they go by
        // there: their stubs, which the run binds (#20595). Read here, ahead
        // of the parser state's suspension.
        let parsing_packages = if is_unit_own_parse() {
            crate::parser::parsing_packages()
        } else {
            Vec::new()
        };
        // The innermost package or role whose body the parse is reading,
        // which the fragment's `$?PACKAGE` names (#20998).
        let package_scope = crate::parser::parsing_package_scope();
        let require_stubs = if (!nested || program_nested) && is_unit_own_parse() {
            crate::parser::unit_require_stubs()
        } else {
            Vec::new()
        };
        // A lexical class of a scope around it (or of the unit's top level)
        // the parse composed under its declaration-site key, which the run
        // binds the name to (ADR-20414; ADR-0047 D1).
        let lexical_type = |name: &str| {
            (!nested || program_nested)
                && is_unit_own_parse()
                && (unit.lexical_types.iter().any(|(known, _)| known == name)
                    || unit.lexical_enum_values.iter().any(|(known, _)| known == name))
        };
        let unit_type = |name: &str| {
            lexical_type(name)
                || (!nested || program_nested)
                && is_unit_own_parse()
                && !inner_symbol(name)
                && (self
                    .dispatch
                    .parse_composed_packages
                    .contains(&crate::symbol::Symbol::intern(name))
                    // A value of an enum the parse composed (ADR-20414).
                    || self
                        .dispatch
                        .parse_composed_enum_values
                        .contains(&crate::symbol::Symbol::intern(name))
                    || require_stubs.iter().any(|stub| stub == name))
                // A package whose body is being parsed: its stub (#20595).
                || parsing_packages.iter().any(|(named, _)| named == name)
        };
        // A type or enum value of the program's top level the parse made,
        // which a routine the `BEGIN` calls reaches as the unit's (ADR-20414):
        // not a lexical type of a scope around the `BEGIN`, which a routine
        // declared outside that scope does not see, nor a name such a scope
        // binds, which the run would bind to the scope's.
        let routine_type = |name: &str| {
            (!nested || program_nested)
                && is_unit_own_parse()
                && !inner_symbol(name)
                && (self
                    .dispatch
                    .parse_composed_packages
                    .contains(&crate::symbol::Symbol::intern(name))
                    || self
                        .dispatch
                        .parse_composed_enum_values
                        .contains(&crate::symbol::Symbol::intern(name)))
        };
        // An undeclared variable under `no strict` is a package variable of
        // `GLOBAL` (ADR-20414 B1), which the run reaches by name as the unit
        // does: the program's, outside a package body, and not a name a scope
        // around it declares.
        let package_var = |name: &str| {
            unit.no_strict
                && (is_unit_own_parse() || is_eval_parse() || is_ast_unit_parse())
                && parsing_packages.is_empty()
                && !unit.inner_names.iter().any(|inner| inner == name)
                && crate::runtime::pragma_strict::is_no_strict_auto_name(name)
        };
        // Read before the parse is suspended: the analysis and the run ask it
        // while it is.
        let unit_names = crate::parser::unit_names();
        // `$Pkg::x` of a plain `our $x` of a package the unit finished ahead
        // of the `BEGIN` (ADR-20414 B1): the package's stash entry, which the
        // run reaches by name as the unit does. Outside a package body, where
        // `Pkg` might name a nested package, and not a package a scope around
        // it declares lexically.
        let package_our = |name: &str| {
            parsing_packages.is_empty()
                && unit_names.package_our_var(name)
                    .is_some_and(|package| !inner_symbol(package))
        };
        // A plain `our` variable of a block, routine or package body around
        // the program's `BEGIN` (ADR-20414 B1): its stash entry, by name.
        let scope_our = |name: &str| match scope_var(name) {
            Some(crate::parser::ScopeVarReach::Our(key))
                if program_nested && unit.inner_names.iter().any(|inner| inner == name) =>
            {
                Some(key.clone())
            }
            _ => None,
        };
        // `Q::x` of an `our sub` a parse-time compose of the package `Q`
        // installed ahead of the `BEGIN` (ADR-20414 B1). Outside a package
        // body, where `Q` might name a nested package, and only while `Q`
        // names that package where the `BEGIN` stands: a scope around it that
        // binds `Q` binds it to the package it composed, or to another one.
        let package_sub = |name: &str| {
            (!nested || program_nested)
                && is_unit_own_parse()
                && parsing_packages.is_empty()
                && self
                    .dispatch
                    .parse_package_subs
                    .contains(&crate::symbol::Symbol::intern(name))
                && crate::qualified::package_ancestors(crate::symbol::Symbol::intern(name))
                    .last()
                    .is_some_and(|first| {
                        let first = first.as_str();
                        !inner_symbol(first)
                            || unit
                                .lexical_types
                                .iter()
                                .find(|(known, _)| known.as_str() == first)
                                .is_some_and(|(_, key)| key.as_str() == first)
                    })
        };
        // A variable the scopes around a program's nested one declare or
        // bind, which only a literal `EVAL`'s text may name unreached.
        let scope_declares_var = |name: &str| {
            program_nested && unit.inner_names.iter().any(|inner| inner == name)
        };
        let scope_constant = |name: &str| {
            program_nested && matches!(scope_var(name), Some(crate::parser::ScopeVarReach::Constant(_)))
        };
        let reach = crate::runtime::begin_prologue::UnitReach {
            scope_constant: &scope_constant,
            imported: &imported,
            package_sub: &package_sub,
            package_var: &package_var,
            package_our: &package_our,
            unit_names: &unit_names,
            scope_our: &scope_our,
            scope_declares_var: &scope_declares_var,
            global_scope_sub: &|name: &str| {
                scope_sub_decl(name).is_some_and(|decl| {
                    matches!(decl, Stmt::SubDecl { scope: crate::ast::SubScope::Our, .. })
                })
            },
            scope_token: &|name: &str| {
                program_nested
                    && !redeclared_tokens.iter().any(|token| token == name)
                    && unit.scope_tokens.iter().any(|(token, _)| token == name)
            },
            unit_type: &unit_type,
            compile_dynamics: (is_unit_own_parse() || is_eval_parse() || is_ast_unit_parse())
                && !nested,
            unit_var: &unit_var,
            caller: &caller,
            caller_var: &caller_var,
            unit_pad: is_unit_own_parse(),
            unit_sub: &body_sub,
            // A name it reaches only at run time finds what the unit has
            // declared so far in the unit pad, when the pad models all of it
            // (ADR-20414 A2).
            dynamic_reach_ok: !nested
                && is_unit_own_parse()
                && (crate::parser::unit_declares_nothing()
                    || crate::parser::unit_pad_models_declarations(&unit_type)),
            literal_eval_ok: (!nested || program_nested) && is_unit_own_parse(),
            repo_unchanged: !nested
                && is_unit_own_parse()
                && crate::parser::parser_lib_paths_unchanged(),
        };
        // The lowering and the run are not part of the unit's parse: a parse
        // they trigger (the lowering itself, a regex compiled at run time)
        // must not see or disturb the unit's parser state, which resumes
        // exactly where it was. Only the check of the names the body uses
        // against what the unit provides reads that state.
        // A class whose compose runs the bodies of the roles it does
        // (#20911): the `BEGIN`'s body is those bodies, for the analysis
        // and the pad's binding; the run is the class's compose, which runs
        // them. Only a plain class of the program's parse: an `our` one, or
        // a lexical one under its declaration-site key (ADR-0047 D1), which
        // the unit's declaration adopts.
        let compose = match unit.compose {
            Some(decl @ Stmt::ClassDecl {
                name,
                is_lexical: false,
                name_expr: None,
                ..
            }) if is_unit_own_parse() => Some((decl, *name, None)),
            Some(decl @ Stmt::ClassDecl {
                name,
                is_lexical: true,
                name_expr: None,
                decl_id,
                ..
            }) if is_unit_own_parse() && *decl_id != 0 => {
                Some((decl, *name, Some(format!("{}\u{0}{decl_id}", name.resolve()))))
            }
            Some(_) => return not_taken("it composes a class the parse does not compose"),
            None => None,
        };
        // What the class's code sees of the scopes around it, as a parse-time
        // compose reads it (`compose_parse_time_package`).
        let (compose_operators, compose_code_vars) = if compose.is_some() {
            (crate::parser::visible_user_infix_subs(), crate::parser::scope_code_var_names())
        } else {
            (Vec::new(), Vec::new())
        };
        let suspended = crate::parser::unit_state::suspend();
        let compose_lowered = match compose {
            Some((decl, _, _)) => match crate::rakuast::frontend::finish_composed_unit(
                vec![crate::runtime::compile_time_sub::static_body_decl(decl)],
                &compose_operators,
            ) {
                Ok(lowered) => Some(lowered),
                Err(_) => return not_taken("the class it composes does not lower"),
            },
            None => None,
        };
        // The parser's tree is lowered for the compiler as the whole unit's
        // is (`parse_compilation_unit_of`); the phaser alone needs nothing of
        // the rest of the unit to lower, since a closed body names none of it.
        let lowered = crate::rakuast::frontend::finish_parse_time_statements(vec![token_begin.as_ref().unwrap_or(begin).clone()])
            .map(|lowered| crate::runtime::compile_time_begin_pad::begin_declaration_as_assignment(lowered, &declares));
        let closed = match lowered.as_deref() {
            Ok([Stmt::Phaser { body, bare, .. }]) => {
                crate::runtime::begin_prologue::begin_body_core_names(body, *bare, &reach)
            }
            _ => None,
        };
        drop(suspended);
        let (lowered, closed) = match (lowered, closed) {
            (Ok(lowered), Some(closed)) => (lowered, closed),
            (Err(_), _) => return not_taken("its lowering failed"),
            (Ok(_), None) => return not_taken("its body reaches beyond the closed analysis"),
        };
        // The role bodies a class's compose runs name what the role's
        // declaration, at the unit's top level, sees: a variable or routine
        // a scope around the class binds of the same name is not theirs
        // (#11087), which the run would reach instead.
        if compose.is_some()
            && (closed.unit_vars.iter().any(|name| unit.inner_names.contains(name))
                || closed
                    .unit_subs
                    .iter()
                    .chain(closed.core.iter())
                    .any(|name| unit.inner_symbols.contains(name)))
        {
            return not_taken("a scope around the class it composes shadows a name a role body reaches");
        }
        // The `token`s it declares are its block's lexicals, a scope's
        // declared again included: what the run registers is taken out after
        // it. One a package owns is published to every thread, which cannot
        // be taken back.
        let own_tokens = match lowered.as_slice() {
            [Stmt::Phaser { body, .. }] => self.snapshot_begin_tokens(body),
            _ => None,
        };
        if own_tokens.is_some()
            && !crate::qualified::is_global_package(crate::symbol::Symbol::intern(&self.current_package()))
        {
            return not_taken("it declares a token in a package");
        }
        if closed.core.iter().any(|name| crate::parser::unit_provides_name(name))
            || closed.imported.iter().any(|name| crate::parser::unit_declares_name(name))
            || closed.caller.iter().any(|name| crate::parser::unit_declares_name(name))
            // A variable the unit declares is the unit's, whatever the caller
            // has of the same name (ADR-18342 D2).
            || closed.caller.iter().any(|name| crate::parser::unit_declares_var(name))
            // So is one it declared anywhere, which `no strict` does not
            // make a package variable.
            || closed.package_vars.iter().any(|name| crate::parser::unit_declares_var(name))
        {
            return not_taken("the unit provides a name it uses as a core or imported one");
        }
        // An `EVAL` unit's nested one leaves what it wrote in a variable of a
        // scope around it to its replay, which the prologue's lifting makes
        // the variable's static value (ADR-0134). A variable of the unit's
        // top level is a parse-time copy, not a container the unit adopts, so
        // the replay would bind the bare value and make the variable
        // read-only.
        // TODO: give an `EVAL` unit's top-level variables unit-pad containers,
        // as the program's are (ADR-20166 §2.1), so these run too.
        if nested
            && is_eval_parse()
            && closed
                .unit_vars
                .iter()
                .any(|name| !unit.inner_names.iter().any(|inner| inner == name))
        {
            return not_taken("a nested BEGIN of an EVAL unit reaches a top-level variable");
        }
        // A `use` ahead of it that imports an operator changes what the
        // body's operators mean: the fragment repeats it, so its operators
        // are compiled in that import's scope, and its run binds the
        // imported family in the fragment's own import set
        // (`begin_fragment_imports`), as the unit's run does (#20510).
        let imports_operator = |use_stmt: &Stmt| {
            matches!(use_stmt, Stmt::Use { imports, .. } if imports.iter().any(|name| {
                ["infix:", "prefix:", "postfix:", "circumfix:", "postcircumfix:"]
                    .iter()
                    .any(|category| name.starts_with(category))
            }))
        };
        // The program's own routines it calls, and the ones those call, are
        // installed first, as rakudo has installed each by the time its parser
        // goes on (ADR-20166 slice 4); the unit adopts them
        // (`parse_installed_subs`). Their unit variables are pad containers
        // too. One the install does not take keeps the `BEGIN` in the
        // prologue.
        let mut pad_vars: Vec<String> = closed.unit_vars.clone();
        // The scope variables a scope's `sub` it calls reaches: that routine
        // closes over the variable's cell, so a scalar is bound in one too.
        let mut routine_copies: Vec<String> = Vec::new();
        let mut routines: Vec<(Stmt, Vec<Stmt>)> = Vec::new();
        // Each with whether a scope's `sub` may be meant: a name the body or
        // a scope's `sub` calls, not one a unit routine calls.
        let mut pending: Vec<(String, bool)> =
            closed.unit_subs.iter().map(|name| (name.clone(), true)).collect();
        let mut scope_routines: Vec<String> = Vec::new();
        // The body's operators (`'a' + 'b'`) reach the operator families the
        // unit and the scopes around it declare without naming them: each is
        // installed for the run, as the unit's run has registered it by
        // then. One the parse does not model keeps it in the prologue.
        if !unit.scope_operators.is_empty() {
            if !(program_nested || (!nested && is_unit_own_parse())) {
                return not_taken("the unit extends an operator it may use");
            }
            for name in unit.scope_operators {
                if scope_family(name).is_none() {
                    return not_taken(format!(
                        "it may use the operator {name}, whose family the parse does not model"
                    ));
                }
                pending.push((name.clone(), true));
            }
        }
        // One that reaches names only at run time (an `EVAL`, a `require`)
        // sees the whole unit pad so far: every variable and routine the
        // unit declared ahead of it (ADR-20414 A2).
        if closed.dynamic && !nested {
            for (var, _) in unit.vars {
                if !pad_vars.contains(var) {
                    pad_vars.push(var.clone());
                }
            }
            pending.extend(unit.subs.iter().map(|(name, _)| (name.resolve(), false)));
        }
        let mut seen: Vec<(String, bool)> = Vec::new();
        while let Some((name, scoped)) = pending.pop() {
            if seen.contains(&(name.clone(), scoped)) {
                continue;
            }
            seen.push((name.clone(), scoped));
            // Each declaration the name stands for, with whether it is a
            // scope's and the scope variables it sees as the `BEGIN` does.
            let decls: Vec<(&Stmt, bool, &[String])> = match (
                scoped.then(|| scope_sub(&name)).flatten(),
                scoped.then(|| scope_family(&name)).flatten(),
            ) {
                (Some((decl, visible)), _) => vec![(decl, true, visible.as_slice())],
                (None, Some(members)) => members
                    .iter()
                    .map(|(decl, visible)| (decl, true, visible.as_slice()))
                    .collect(),
                (None, None) => match unit.subs.iter().find(|(known, _)| known.as_str() == name) {
                    Some((_, decl)) => vec![(decl, false, &[][..])],
                    None => {
                        return not_taken(format!(
                            "it calls the unit routine {name}, which is not one plain declaration"
                        ));
                    }
                },
            };
            for (decl, scoped_decl, sees) in decls {
            let scope_decl = scoped_decl.then_some(decl);
            let scope_sub_var = |var: &str| {
                sub_unit_var(var) || (sees.iter().any(|seen| seen == var) && unit_var(var))
            };
            let analyzed = if scope_decl.is_some() {
                if !scope_routines.contains(&name) {
                    scope_routines.push(name.clone());
                }
                crate::runtime::compile_time_sub::analyze_parse_time_sub(decl, &scope_sub_var, &body_sub, &routine_type)
            } else {
                crate::runtime::compile_time_sub::analyze_parse_time_sub(decl, &sub_unit_var, &unit_sub, &routine_type)
            };
            let Some((lowered, reached)) = analyzed
            else {
                return not_taken(format!("the unit routine {name} it calls reaches more than the pad"));
            };
            for var in reached.unit_vars {
                // The run binds one variable per name: a unit variable the
                // routine reaches that a scope around a nested `BEGIN`
                // shadows would be that scope's copy.
                // One a scope's `sub` sees as the `BEGIN` does is that copy.
                let seen_alike = scope_decl.is_some() && sees.contains(&var);
                if seen_alike && !routine_copies.contains(&var) {
                    routine_copies.push(var.clone());
                }
                if program_nested
                    && !seen_alike
                    && (unit.inner_names.contains(&var) || declares_run.contains(&var))
                {
                    return not_taken(format!(
                        "the unit routine {name} reaches {var}, which a scope around it shadows"
                    ));
                }
                if !pad_vars.contains(&var) {
                    pad_vars.push(var);
                }
            }
            pending.extend(reached.unit_subs.into_iter().map(|callee| (callee, scope_decl.is_some())));
            routines.push((decl.clone(), lowered));
            }
        }
        // The imports the body needs, in source order, ahead of it: the `use`
        // statements themselves, whose module is loaded, so running one only
        // imports (a hook module's map is the one its parse-time load
        // recorded for that statement's site).
        let mut program: Vec<Stmt> = uses
            .iter()
            .filter(|u| closed.imported.iter().any(|name| imports_name(u, name)) || imports_operator(u))
            .cloned()
            .collect();
        // The variables of a package, class or role body it reaches, read
        // from the parser's scopes before the parse state is suspended (see
        // `package_copies` below).
        let package_body_vars: Vec<String> = if program_nested {
            pad_vars
                .iter()
                .filter(|name| crate::parser::package_body_scope_var(name))
                .cloned()
                .collect()
        } else {
            Vec::new()
        };
        let suspended = crate::parser::unit_state::suspend();
        if !program.is_empty() {
            match crate::rakuast::frontend::finish_unit(program) {
                Ok(lowered_uses) => program = lowered_uses,
                Err(_) => {
                    drop(suspended);
                    return not_taken("the imports it needs do not lower");
                }
            }
        }
        program.extend(compose_lowered.unwrap_or(lowered));
        // Compiled as the prologue compiles it, so a failure is the same
        // `X::Comp::BeginTime` the prologue would raise.
        // The imports it runs ahead of it bind for the program unit only, as
        // its own parse-time imports do (ADR-17558 §7.19).
        let mut fragment_lexicals = pad_vars.clone();
        fragment_lexicals.extend(closed.caller.iter().cloned());
        // A `BEGIN` in a package body is compiled in that package, as the
        // package's own compile does: `$?PACKAGE` names the innermost one.
        let (code, compiled_fns) = self.compile_program_fragment(
            &program,
            caller_unit || program_nested || unit.wants_value,
            &fragment_lexicals,
            &compose_code_vars,
            Vec::new(),
            package_scope.as_deref(),
        );
        // An `our sub` of a block in it keeps the block's variables, as one of
        // the program's own blocks does.
        self.collect_escaping_our_lexical_names(&code);
        // The unit's variables it reaches are its free variables, which the
        // run resolves by name: bind each to its parse-time copy, starting
        // from what an earlier parse-time `BEGIN` left in it.
        // The inner-scope variables a program's nested one reaches are
        // bound to their scope's static pad containers, which a later
        // `BEGIN` of the scope starts from and the replay binds as the
        // variables' static cells: a closure that captures one holds the
        // static container, as on rakudo (ADR-20690 option A).
        // So is a variable a nested one declares into its own scope.
        let scope_copy = |name: &str| {
            program_nested
                && (unit.inner_names.iter().any(|inner| inner == name)
                    || declares_run.iter().any(|var| var == name))
        };
        // (A declaring one's replay binds the unit variables it reached to
        // the containers it ran against, ahead of its declaration, so a
        // closure it leaves may capture one.)
        let copies: Vec<String> = pad_vars.iter().filter(|name| scope_copy(name)).cloned().collect();
        // A lexical of a package, class or role body is the exception: that
        // body runs once, in the static store of its lexicals, so binding a
        // static container would make the body's run share it. It stays a
        // copy, and a `BEGIN` that keeps the copy past its run waits.
        // TODO: give a package body's run fresh containers for its own
        // lexicals, as rakudo's frame clone does, so these run at parse time.
        let package_copies: Vec<String> = copies
            .iter()
            .filter(|name| package_body_vars.contains(name))
            .cloned()
            .collect();
        // Read from the lowered fragment: the analysis compiles each closure
        // on its own, and the parser's tree still holds `Expr::Ast` nodes
        // only the lowering resolves (#21117).
        if !package_copies.is_empty()
            && crate::runtime::begin_prologue::closure_captures_any(&program, &package_copies)
        {
            drop(suspended);
            return not_taken("a closure keeps a parse-time copy of a package body variable");
        }
        // What it stores in a stash entry outlives the run, and could keep a
        // parse-time copy (`@l = [\($p)]`), not the variable the body's run
        // binds.
        if !package_copies.is_empty()
            && !(closed.scope_ours.is_empty() && closed.package_ours.is_empty())
        {
            drop(suspended);
            return not_taken("a stash entry may keep a parse-time copy of a package body variable");
        }
        // A pragma that changes the declarations compiled after it (`use
        // fatal`, `use variables :D`) would apply to the run's copies of the
        // scope's routines, tokens and variables only where their originals
        // follow it, which the copies do not record.
        // TODO: copy each declaration with the pragmas ahead of it in its
        // scope, as the prologue's lifting guards them (`pragmas::Guard`).
        if program_nested
            && unit.scope_pragmas.iter().any(|pragma| {
                !matches!(
                    crate::parser::scope_pragma::repeat_of(pragma),
                    Some(crate::parser::scope_pragma::Repeat::Anywhere)
                )
            })
            && (!copies.is_empty() || !scope_routines.is_empty() || !redeclared_tokens.is_empty())
        {
            drop(suspended);
            return not_taken("a pragma of its scope applies to a declaration the run copies");
        }
        let mut stash_aliases: Vec<(String, Option<Value>)> = Vec::new();
        let mut wrapped: Vec<String> = Vec::new();
        let saved: Vec<(String, Option<Value>)> = pad_vars
            .iter()
            .map(|name| {
                let left = if let Some(ty) = declared_type.as_deref().filter(|_| declares_run.contains(name)) {
                    Some(self.typed_begin_start(name, ty))
                } else if program_nested && declares_run.iter().any(|var| var == name) {
                    None
                } else if (nested && !program_nested) || scope_copy(name) {
                    match scope_var(name) {
                        Some(crate::parser::ScopeVarReach::Plain(left)) => {
                            left.as_ref().map(crate::ast::Literal::to_value)
                        }
                        // A term constant holds its value (#20758).
                        Some(crate::parser::ScopeVarReach::Constant(value)) => Some(value.to_value()),
                        // A typed one starts from its typed container, which
                        // what a `BEGIN` leaves in it keeps.
                        Some(crate::parser::ScopeVarReach::Typed(ty, left)) => {
                            Some(left.as_ref().map_or_else(
                                || self.typed_begin_start(name, ty),
                                crate::ast::Literal::to_value,
                            ))
                        }
                        // A defaulted one starts from its static container.
                        Some(crate::parser::ScopeVarReach::Defaulted(cell, left)) => {
                            Some(left.as_ref().unwrap_or(cell).to_value())
                        }
                        // A parameter holds its type object at BEGIN time;
                        // an array or hash one an empty container of its
                        // type (`Array[Int].new()` for `Int @a`).
                        Some(crate::parser::ScopeVarReach::Param(type_constraint)) => {
                            Some(match type_constraint.as_deref() {
                                None if name.starts_with('&') => {
                                    Value::package(crate::sym!("Callable"))
                                }
                                // A typed one holds the parameterized
                                // `Callable` (`Callable[Int]` for `Int &cb`),
                                // a smiley kept (`Callable[Str:D]`).
                                Some(ty) if name.starts_with('&') => Value::parametric_role(
                                    crate::sym!("Callable"),
                                    vec![Value::package(crate::symbol::Symbol::intern(
                                        ty.split(['(', '[']).next().unwrap_or(ty),
                                    ))],
                                ),
                                _ if !name.starts_with(['@', '%']) => {
                                    crate::runtime::compile_time_begin_pad::param_begin_time_value(type_constraint.as_deref())
                                }
                                Some(ty) => self.typed_begin_start(name, ty),
                                None => crate::runtime::compile_time_begin_pad::parse_time_var_start(name),
                            })
                        }
                        _ => None,
                    }
                } else {
                    unit.vars
                        .iter()
                        .find(|(var, _)| var == name)
                        .and_then(|(_, value)| value.as_ref().map(crate::ast::Literal::to_value))
                };
                // A variable the `BEGIN` declares starts plain: the replay
                // declares it with the value it is left with.
                let start = if (nested && !program_nested)
                    || scope_copy(name)
                    || ast_unit
                    || declares_run.contains(name)
                {
                    left.unwrap_or_else(|| crate::runtime::compile_time_begin_pad::parse_time_var_start(name))
                } else {
                    // The program's unit pad (ADR-20166 §2.1): the variable's
                    // own container, which the unit adopts when it runs (the
                    // parser's replay binds it), so what a closure made here
                    // captures is the variable the program writes.
                    left.unwrap_or_else(|| crate::runtime::compile_time_begin_pad::unit_pad_container(name))
                };
                // It is a new variable: the type of one the calling code
                // declared by its name is not its own.
                if declares_run.contains(name)
                    && let Some(record) = self.var_type_constraint_record_key(name)
                {
                    let previous = self.env.insert(record.clone(), Value::NIL);
                    stash_aliases.push((record, previous));
                }
                // An `our` scalar's container is its stash entry too, which
                // the run reaches as `$GLOBAL::x` (ADR-20414 B1).
                if !nested
                    && is_unit_own_parse()
                    && !name.starts_with(['@', '%'])
                    && unit_names.our_var(name)
                {
                    self.env.insert(format!("GLOBAL::{name}"), start.clone());
                }
                // An array or hash is bound in a shared cell, as a run-time
                // closure captures one (ADR-0024): a routine the run installs
                // or makes reaches the variable through the cell, so its
                // element store is made in the pad's node, not in a copy of
                // its own (#20485). The cell comes off again after the run.
                // So is a scalar copy a scope's `sub` reaches: the routine
                // the run installs writes through the cell, which the
                // `BEGIN`'s own code reads.
                let start = if name.starts_with(['@', '%']) && !start.is_container_ref() {
                    Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(start)))
                } else if !start.is_container_ref()
                    && (routine_copies.contains(name)
                        || (((nested && !program_nested) || scope_copy(name))
                            && !declares_run.contains(name)))
                {
                    // A scope's scalar copy is a Scalar cell too, as the
                    // variable is: a by-name store into a bare `Any` under a
                    // type's name (`$Int`) would read it as a type slot (#20731).
                    wrapped.push(name.clone());
                    Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(start)))
                } else {
                    start
                };
                // An `our @a` / `%h` is reached as `@GLOBAL::a` / `%GLOBAL::h`
                // too: the stash name is bound to the same cell for the run,
                // so a store through either name reaches the pad's node (#20606).
                if !nested
                    && is_unit_own_parse()
                    && name.starts_with(['@', '%'])
                    && unit_names.our_var(name)
                {
                    let alias = format!("{}GLOBAL::{}", &name[..1], &name[1..]);
                    stash_aliases.push((alias.clone(), self.env.insert(alias, start.clone())));
                }
                // A term constant is reached by its term key, as at run time: an
                // `EVAL` of the `BEGIN` looks the bare word up by it.
                if unit_names.constant(name) || scope_constant(name) {
                    let key = crate::term_names::term_key(name);
                    stash_aliases.push((key.clone(), self.env.insert(key, start.clone())));
                }
                // The container is the variable's, so it carries its name
                // (`$_.VAR.name` in a `will begin`), as the run's does. An
                // array's or a hash's is the aggregate's descriptor (#20883).
                crate::value::name_container_cell(&start, name);
                crate::runtime::compile_time_begin_pad::name_pad_aggregate(&start, name);
                (name.clone(), self.env.insert(name.clone(), start))
            })
            .collect();
        // The routines are installed over the bound variables, so a closure
        // they make, and their own frames, see the pad containers. Installed
        // in dependency order is not needed: a routine finds another by name
        // when it is called, and all of them are installed by then.
        // The scopes' routines are lexical to their scopes: what their
        // install registers is taken out again after the run, and the unit
        // does not adopt it.
        // A plain routine of a scope with a declaration site has a static
        // prototype (ADR-20879 R1): a wrap the run makes on it is taken into
        // the prototype after the run, and the declaration's registration
        // starts from it.
        let package = crate::symbol::Symbol::intern(&self.current_package());
        let prototyped: Vec<(String, u64)> = scope_routines
            .iter()
            .filter_map(|name| {
                let Stmt::SubDecl { multi: false, name_expr: None, spans: Some(spans), .. } =
                    scope_sub_decl(name)?
                else {
                    return None;
                };
                (spans.site.0 != 0).then(|| (name.clone(), spans.site.0))
            })
            .collect();
        // So does a `proto` of a scope around it, the program's top level
        // included: a dispatchee the run adds to it is taken into the
        // prototype after the run, and the declaration's registration starts
        // from it (#20895).
        let proto_prototyped: Vec<(String, u64)> = scope_routines
            .iter()
            .filter(|_| program_nested || (!nested && is_unit_own_parse()))
            .filter_map(|name| {
                // The family's `proto` (the one its outermost scope
                // declares), or the derived dispatcher of the deepest scope
                // that adds candidates under it, keyed by that scope's first
                // candidate (#20908): a member of the family the run installs.
                let (_, site) = unit.scope_protos.iter().rev().find(|(known, _)| known == name)?;
                scope_family(name)?
                    .iter()
                    .any(|(decl, _)| match decl {
                        Stmt::ProtoDecl { is_method: false, spans: Some(spans), .. }
                        | Stmt::SubDecl { multi: true, spans: Some(spans), .. } => {
                            spans.site.0 == *site
                        }
                        _ => false,
                    })
                    .then(|| (name.clone(), *site))
            })
            .collect();
        let changeable: Vec<(String, &str)> = prototyped
            .iter()
            .map(|(name, _)| (name.clone(), "wrap"))
            .chain(proto_prototyped.iter().map(|(name, _)| (name.clone(), "add_dispatchee")))
            .collect();
        if !scope_routines.is_empty()
            && let Stmt::Phaser { body, .. } = begin
            && crate::runtime::compile_time_begin_keeps::keeps_scope_routine(body, &scope_routines, &changeable)
        {
            drop(suspended);
            return not_taken("it keeps a routine of its scope past its run");
        }
        // A wrap chain kept under the name already could not be told from
        // the one the run makes on the scope's routine.
        if prototyped.iter().any(|(name, _)| self.routine_name_has_wrap_chain(name, package)) {
            drop(suspended);
            return not_taken("a routine of its scope shares its name with a wrapped one");
        }
        let scope_routine_snapshot = (!scope_routines.is_empty())
            .then(|| self.snapshot_routine_names(&scope_routines));
        for (decl, lowered) in &routines {
            let installed = self.install_lowered_parse_time_sub(ParseKind::Program, decl, lowered)
                // A scope's `proto` the install registered starts from the
                // dispatchees an earlier `BEGIN` left on its prototype, as
                // the run's will.
                && match decl {
                    Stmt::ProtoDecl { name, spans: Some(spans), is_method: false, .. } => self
                        .adopt_scope_proto_prototype(spans.site.0, name.as_str())
                        .is_ok(),
                    // So does a scope's derived dispatcher, with its first
                    // candidate (#20908).
                    Stmt::SubDecl { name, spans: Some(spans), multi: true, .. }
                        if proto_prototyped.iter().any(|(_, site)| *site == spans.site.0) =>
                    {
                        self.adopt_scope_proto_prototype(spans.site.0, name.as_str()).is_ok()
                    }
                    _ => true,
                };
            if !installed {
                if let Some(snapshot) = scope_routine_snapshot {
                    self.restore_scope_routines(&scope_routines, snapshot);
                }
                for (name, previous) in saved {
                    match previous {
                        Some(previous) => {
                            self.env.insert(name, previous);
                        }
                        None => {
                            self.env.remove(&name);
                        }
                    }
                }
                drop(suspended);
                return not_taken("a unit routine it calls does not install");
            }
        }
        // The installed copy starts from the prototype an earlier `BEGIN`
        // left, as the run's routine will.
        // The installed copy is the routine the run's wraps land on; its
        // chain goes back to the prototype after the run.
        let prototyped: Vec<(u64, Value)> = prototyped
            .into_iter()
            .filter_map(|(name, site)| {
                let routine = self.resolve_code_var(&name);
                if routine.is_nil() {
                    return None;
                }
                self.adopt_scope_routine_prototype(site, &routine);
                Some((site, routine))
            })
            .collect();
        // A `Str.AST` unit's parse runs inside the caller's frame, which this
        // run must leave as it was: a nested run (ADR-18342 D1). The program's
        // parse has no frame yet.
        // A variable of the frame that called `Str.AST` that lives only in
        // that frame's slot is published by name for the run, which reads
        // and writes it there, and its value goes back into the slot after.
        // The slot is the variable: an env entry of the same name may be stale.
        // A plain scalar is published as a shared cell, boxed in the slot as
        // well: a closure the run makes captures the cell, so its writes reach
        // the variable during the run and after it (#20960).
        let published: Vec<(String, usize, bool, bool)> = closed
            .caller
            .iter()
            .filter_map(|name| {
                let slot = self.caller_local_slot(name)?;
                let rebound = self
                    .running_code()
                    .is_some_and(|code| code.rebound_slots.contains(&(slot as u32)));
                Some((name.clone(), slot, self.env.get(name.as_str()).is_some(), rebound))
            })
            .collect();
        for (name, slot, _, rebound) in &published {
            // A scalar's name carries no sigil.
            if !name.starts_with(['@', '%', '&']) {
                self.box_scalar_local_cell(None, *slot, name, *rebound);
            }
            let value = self.locals[*slot].clone();
            self.env.insert(name.clone(), value);
        }
        // A `BEGIN` block has its own `$!` and `$/`: what a `try` or a match
        // in it sets does not reach the unit's.
        // The routines the body declares itself are lexical to its block: what
        // they register is taken out again after the run (ADR-20166).
        let own_routines = (!closed.own_subs.is_empty())
            .then(|| self.snapshot_routine_names(&closed.own_subs));
        let saved_specials: Vec<(&str, Option<Value>)> = ["!", "/", "_"]
            .into_iter()
            .map(|name| (name, self.env.get(name).cloned()))
            .collect();
        // The program's top-level one also has its own `$_`, in its static
        // state: a fresh container (ADR-20414).
        if !nested && is_unit_own_parse() {
            self.env.insert("_".to_string(), crate::runtime::compile_time_begin_pad::unit_pad_container("_"));
        }
        // The unit's `require` stubs are lexicals of its pad: bound for the
        // run where no package of that name resolves, taken away after it.
        let mut stub_bindings: Vec<(String, Option<Value>)> = Vec::new();
        for stub in &require_stubs {
            if self.env.get(stub.as_str()).is_none() {
                let package = Value::package(crate::symbol::Symbol::intern(stub));
                let previous = self.env.insert(stub.clone(), package);
                stub_bindings.push((stub.clone(), previous));
            }
        }
        if (!nested || program_nested) && is_unit_own_parse() {
            self.bind_parse_lexical_types(unit.lexical_types, &mut stub_bindings);
            self.bind_parse_lexical_enum_values(unit.lexical_enum_values, &mut stub_bindings);
        }
        self.bind_parsing_packages(&parsing_packages, &mut stub_bindings);
        // The name a lexical class it composes binds is its scope's: the
        // run's registration binds it (and its type-only key), which the
        // compose leaves unbound (`compose_parse_time_package`).
        if let Some((_, name, Some(_))) = &compose {
            let short = name.resolve();
            for key in [crate::term_names::lexical_type_key(&short), short.to_string()] {
                let previous = self.env.get(key.as_str()).cloned();
                stub_bindings.push((key, previous));
            }
        }
        // A package variable it reaches under `no strict` lives in the
        // package store: bound by name for the run, from what an earlier
        // `BEGIN` left there, and moved back there after it (an
        // autovivifying element store makes it in the env only).
        let package_env: Vec<String> = closed
            .package_vars
            .iter()
            .filter(|name| self.env.get(name.as_str()).is_none())
            .cloned()
            .collect();
        for name in &package_env {
            if let Some(value) = self.get_our_var(name) {
                self.env.insert(name.clone(), value);
            }
        }
        // The run is under the `no strict` that let it reach them, which has
        // not run yet: a method call on an undeclared `@a` (`@a.push(3)`)
        // auto-declares it only under the pragma's mark (#21249).
        let strict_mark = (!closed.package_vars.is_empty())
            .then(|| self.swap_strict_pragma_mark(Some(Value::FALSE)));
        // An `our` variable of a package it reaches by a qualified name: its
        // stash entry, from its static state (an empty array or hash; a
        // scalar's undefined value needs no entry) unless an earlier `BEGIN`
        // made it. The package's declaration adopts it when it runs.
        for name in &closed.package_ours {
            if self.get_our_var(name).is_some() {
                continue;
            }
            let start = match name.as_bytes().first() {
                Some(b'@') => Value::real_array(Vec::new()),
                Some(b'%') => Value::hash(crate::value::ValueMap::default()),
                _ => continue,
            };
            self.set_our_var(name.clone(), start);
        }
        // An `our` variable of a scope around it: its lexical name is bound
        // to the stash entry for the run. Unless an earlier `BEGIN` made the
        // entry, it is published in its static state first: a Scalar cell,
        // as the declaration of an `our` scalar makes, or an empty Array or
        // Hash. What the run leaves goes back to the entry, which the
        // declaration adopts when it runs.
        let scope_our_saved: Vec<(String, String, Option<Value>)> = closed
            .scope_ours
            .iter()
            .map(|(name, key)| {
                let entry = self.get_our_var(key).unwrap_or_else(|| {
                    let entry = crate::runtime::compile_time_begin_pad::unit_pad_container(name);
                    crate::value::name_container_cell(&entry, name);
                    self.set_our_var(key.clone(), entry.clone());
                    entry
                });
                (name.clone(), key.clone(), self.env.insert(name.clone(), entry))
            })
            .collect();
        // Its variables are not the running routine's: a read-only parameter
        // of the same name around the `EVAL` does not make them read-only.
        let readonly_frame = crate::vm::vm_call_state_guard::ReadonlyFrameGuard::new(self);
        for name in pad_vars.iter() {
            self.lexicals.unmark_readonly(name);
        }
        // Its first statement carries no line of its own.
        let outer_line = self.cur_source_line;
        if let Some(line) = unit.line {
            self.cur_source_line = line;
        }
        // It runs in the package whose body it stands in, which a string
        // `EVAL` in it compiles in.
        let outer_package = self.current_package_sym();
        if let Some(package) = &package_scope {
            self.set_current_package_sym(crate::symbol::Symbol::intern(package));
        }
        // A variable the block itself declares ends with it (#25432).
        // One declared in the value of an expression has no slot.
        let slotless = code.ops.iter().filter_map(|op| match op {
            crate::opcode::OpCode::SetVarDynamic { name_idx, .. } => {
                code.constants[*name_idx as usize].as_str()
            }
            _ => None,
        });
        let own_variables: Vec<String> = code
            .locals
            .iter()
            .map(String::as_str)
            .chain(slotless)
            .filter(|name| !saved.iter().any(|(kept, _)| kept == name))
            .filter(|name| self.env.get(name).is_none())
            .map(str::to_string)
            .collect();
        let result = crate::runtime::begin_fragment_imports::with_begin_fragment_run(|| {
            // A module may compile inside a running frame (a run-time
            // `require`, `$*REPO.need`), which the run must leave as it was.
            if caller_unit || parse_kind() == Some(ParseKind::Module) {
                self.run_nested(&code, &compiled_fns)
            } else {
                self.run_top(&code, &compiled_fns)
            }
        });
        self.set_current_package_sym(outer_package);
        self.cur_source_line = outer_line;
        drop(readonly_frame);
        for name in own_variables {
            self.env.remove(&name);
        }
        for (name, key, previous) in scope_our_saved {
            let left = match previous {
                Some(previous) => self.env.insert(name, previous),
                None => self.env.remove(&name),
            };
            if let Some(left) = left {
                self.set_our_var(key, left);
            }
        }
        if let Some(previous) = strict_mark {
            self.swap_strict_pragma_mark(previous);
        }
        for name in package_env {
            if let Some(value) = self.env.remove(&name) {
                self.persist_no_strict_package_var(crate::symbol::Symbol::intern(&name), &value);
            }
        }
        for (stub, previous) in stub_bindings {
            match previous {
                Some(previous) => {
                    self.env.insert(stub, previous);
                }
                None => {
                    self.env.remove(&stub);
                }
            }
        }
        if let Some(snapshot) = own_routines {
            self.restore_routine_names(&closed.own_subs, snapshot);
        }
        if let Some(snapshot) = own_tokens {
            self.types.restore_begin_tokens(snapshot);
        }
        for (site, routine) in &prototyped {
            self.take_scope_routine_prototype(*site, routine);
        }
        if let Some(snapshot) = scope_routine_snapshot {
            for (name, site) in &proto_prototyped {
                // The scope's candidate the `BEGIN` follows (#20934).
                let anchor = super::scope_routine_prototype::dispatchee_anchor(
                    scope_family(name).into_iter().flatten().map(|(decl, _)| decl),
                );
                self.take_scope_proto_prototype(*site, name, package, &snapshot, anchor);
            }
            self.restore_scope_routines(&scope_routines, snapshot);
        }
        for (name, previous) in saved_specials {
            match previous {
                Some(previous) => {
                    self.env.insert(name.to_string(), previous);
                }
                None => {
                    self.env.remove(name);
                }
            }
        }
        for (name, slot, had_env, _) in published {
            let value = if had_env {
                self.env.get(name.as_str()).cloned()
            } else {
                self.env.remove(&name)
            };
            if let Some(value) = value {
                self.locals[slot] = value;
            }
        }
        // The `@GLOBAL::a` / `%GLOBAL::h` aliases come off with the cell.
        for (alias, previous) in stash_aliases {
            match previous {
                Some(previous) => {
                    self.env.insert(alias, previous);
                }
                None => {
                    self.env.remove(&alias);
                }
            }
        }
        let mut left = Vec::with_capacity(saved.len());
        for (name, previous) in saved {
            // An `our` variable's pad container is its `GLOBAL` stash entry,
            // which stays published: the unit's declaration adopts it, and
            // `GLOBAL::<$x>` names it (ADR-20414 B1).
            // (An `our @a` or `%h` publishes the container the unit adopts
            // when its declaration runs.)
            // A constant is the unit's (or its scope's) to declare: nothing
            // is left for it.
            // One of the unit that a scope's variable does not hide counts in a
            // nested `BEGIN` too.
            if ((!nested || program_nested && !unit.inner_names.contains(&name))
                && is_unit_own_parse()
                && unit_names.constant(&name))
                || (program_nested
                    && matches!(scope_var(&name), Some(crate::parser::ScopeVarReach::Constant(_))))
            {
                match previous {
                    Some(previous) => {
                        self.env.insert(name, previous);
                    }
                    None => {
                        self.env.remove(&name);
                    }
                }
                continue;
            }
            if !nested
                && is_unit_own_parse()
                && !name.starts_with(['@', '%'])
                && unit_names.our_var(&name)
            {
                let value = self.env.get(&name).cloned().unwrap_or(Value::NIL);
                self.publish_parse_time_our_var(&name, &value);
                left.push((name, value));
                continue;
            }
            let value = match previous {
                Some(previous) => self.env.insert(name.clone(), previous),
                None => self.env.remove(&name),
            };
            let value = value.unwrap_or(Value::NIL);
            let value = self.native_begin_start(&name, &value).unwrap_or(value);
            // A scalar of a scope around it keeps its container: that is the
            // scope's static pad container, which a closure the run made
            // captured, and which the replay binds as the variable's static
            // cell (ADR-20690 option A).
            let static_scalar = !name.starts_with(['@', '%'])
                && scope_copy(&name)
                && !declares_run.contains(&name)
                && !package_copies.contains(&name);
            let value = if (name.starts_with(['@', '%']) || wrapped.contains(&name))
                && !static_scalar
                && value.is_container_ref()
            {
                value.deref_container()
            } else {
                value
            };
            // A package body's scalar stays a copy (see `package_copies`),
            // but the replay binds the variable to what is left here: a bare
            // value would make the body's `$p = 3` an assignment through a
            // binding to a value or type object, which dies. It gets a
            // writable container of its own holding the value (#20022).
            let value = if !name.starts_with(['@', '%', '&'])
                && package_copies.contains(&name)
                && !value.is_container_ref()
            {
                value.into_container_ref()
            } else {
                value
            };
            // A bare `BEGIN my $x = EXPR` declares `$x` with the value `EXPR`
            // gave (ADR-18342 D5); every other variable keeps its pad
            // container, which the unit binds.
            let (name, value) = match declares_run.iter().position(|run| *run == name) {
                Some(at) => (declares[at].clone(), value.deref_container()),
                None => (name, value),
            };
            left.push((name, value));
        }
        drop(suspended);
        if is_eval_parse() {
            EVAL_BEGIN_RUNS.with(|cell| cell.set(cell.get() + 1));
        }
        // An `exit` in it ends the process here, before the rest of the unit
        // is parsed (rakudo: `BEGIN { plan 1; skip-rest; exit }; 1 +;` reports
        // no syntax error). The parse stops with this error, which the
        // program's run does not report: it sees the exit and finishes.
        if self.control.halted {
            return BeginOutcome::Failed(RuntimeError::new("exit in a parse-time BEGIN").into());
        }
        // The unit's declaration of the class adopts what the compose made
        // (`parse_composed_packages`), as for a declarative package.
        if let (Some((_, name, site)), Ok(_)) = (compose, &result) {
            let fq = if let Some(site) = site {
                crate::symbol::Symbol::intern(&site)
            } else if self.current_package_is_global_name() {
                name
            } else {
                crate::symbol::Symbol::intern(self.current_package_qualified(name.resolve()))
            };
            self.dispatch.parse_composed_packages.insert(fq);
        }
        let left: Vec<(String, crate::ast::Literal)> = left
            .into_iter()
            .map(|(name, value)| (name, crate::ast::Literal::hosted(value)))
            .collect();
        match result {
            Ok(value) if is_ast_unit_parse() => BeginOutcome::RanKept(
                left,
                value
                    .filter(|value| !value.is_nil())
                    .map(crate::ast::Literal::hosted),
            ),
            Ok(value) => BeginOutcome::Ran(
                left,
                value
                    .filter(|_| program_nested || is_eval_parse() || unit.wants_value)
                    .filter(|value| !value.is_nil())
                    .map(crate::ast::Literal::hosted),
                replay_unsafe,
            ),
            Err(err) => match &unit.trait_target {
                Some(target) => BeginOutcome::Failed(self.trait_argument_error(err, target).into()),
                None => BeginOutcome::Failed(err.into()),
            },
        }
    }

    /// The slot of the variable `name` (the compiler's name) in the frame that
    /// is running, which called `Str.AST` (ADR-18342 D2).
    // Cost: O(l), l = the frame's locals.
    fn caller_local_slot(&self, name: &str) -> Option<usize> {
        self.running_code()?.locals.iter().rposition(|local| local == name)
    }
}
