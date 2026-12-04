//! The interpreter's side of a parse-time `BEGIN` (ADR-17558 slice 5): a
//! statement-form `BEGIN` of the program's top level runs when the parser
//! reaches it, in the interpreter that will run the program, interleaved with
//! the parse-time `use` loads in source order, as on rakudo.
//!
//! It runs there only when that is unobservable apart from the order: its body
//! reaches nothing of the unit, which has no frame yet
//! (`begin_prologue::begin_body_is_closed`). Any other `BEGIN` keeps its place
//! in the unit's BEGIN-time prologue (ADR-0134), and so does every compile-time
//! effect after it, a `use` included (ADR-17558 §7.1's transitional rule).

use super::*;
use crate::compile_time_loader::BeginOutcome;

thread_local! {
    /// The kind of the innermost parse with a loader on this thread: only the
    /// program's and a `Str.AST` unit's unit-level `BEGIN`s run at parse time
    /// for now.
    static PARSE_KIND: std::cell::Cell<Option<ParseKind>> = const { std::cell::Cell::new(None) };
    /// Whether the innermost parse with a loader on this thread is a
    /// `Str.AST` unit's (ADR-18342 D1): its unit-level `BEGIN`s run at parse
    /// time too, and the tree keeps each one, marked as run (D3).
    static AST_UNIT_PARSE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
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
    let result = parse();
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

impl Interpreter {
    /// Run a unit-level statement-form `BEGIN` the parser just finished, if
    /// the parse is the program's and the body reaches nothing of the unit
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
        if !is_program_parse() && !is_ast_unit_parse() {
            return BeginOutcome::NotTaken;
        }
        // A `BEGIN` in a block, a routine or a package body runs at parse
        // time in a `Str.AST` unit only (ADR-18342 slice 4); the program's
        // stays in the BEGIN-time prologue.
        let nested = unit.nested;
        // The program's nested one (in a routine, a block, a package body)
        // reaches only the unit's own variables that no enclosing scope
        // shadows, through their unit-pad containers; its replay, a `BEGIN`
        // where it stood, is lifted to the unit's prologue (ADR-20166).
        let program_nested = nested && !is_ast_unit_parse();
        let uses = unit.uses;
        let imports_name = |use_stmt: &Stmt, name: &str| {
            matches!(use_stmt, Stmt::Use { imports, .. } if imports.iter().any(|i| i == name))
        };
        let imported = |name: &str| uses.iter().any(|u| imports_name(u, name));
        // `BEGIN my $x = EXPR` declares `$x` in the unit (ADR-18342 D5): it
        // runs as `BEGIN { $x = EXPR }` over a unit variable `$x`, and what it
        // leaves is that variable's value.
        // (A nested one would declare into its own scope, not the unit's.)
        let declares = Self::begin_declared_scalar(begin).filter(|_| !nested);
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
            if program_nested {
                return !unit.inner_names.iter().any(|inner| inner == name)
                    && unit.vars.iter().any(|(var, _)| var == name);
            }
            if nested {
                return matches!(
                    scope_var(name),
                    Some(
                        crate::parser::ScopeVarReach::Plain(_)
                            | crate::parser::ScopeVarReach::Param(_)
                    )
                );
            }
            unit.vars.iter().any(|(var, _)| var == name) || declares.as_deref() == Some(name)
        };
        // A `Str.AST` unit's outer scope is the scope that called `.AST`
        // (ADR-18342 D2): its routines and variables, by name in the env the
        // call runs in. The program's unit has none.
        let ast_unit = is_ast_unit_parse();
        let caller = |name: &str| {
            ast_unit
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
            (!nested || (scope_var(name).is_none() && Self::ordinary_var_name(name)))
                && (self.env.get(name).is_some() || self.caller_local_slot(name).is_some())
        };
        // A routine the program's top level declared ahead of the `BEGIN`,
        // which the loader installs before running it (ADR-20166 slice 4).
        let unit_sub = |name: &str| {
            !nested
                && is_program_parse()
                && unit.subs.iter().any(|(known, _)| known.resolve() == name)
        };
        let reach = crate::runtime::begin_prologue::UnitReach {
            imported: &imported,
            unit_var: &unit_var,
            caller: &caller,
            caller_var: &caller_var,
            unit_pad: is_program_parse(),
            unit_sub: &unit_sub,
            dynamic_reach_ok: !nested
                && is_program_parse()
                && crate::parser::unit_declares_nothing(),
            repo_unchanged: !nested
                && crate::runtime::compile_time_begin::is_program_parse()
                && crate::parser::parser_lib_paths_unchanged(),
        };
        // The lowering and the run are not part of the unit's parse: a parse
        // they trigger (the lowering itself, a regex compiled at run time)
        // must not see or disturb the unit's parser state, which resumes
        // exactly where it was. Only the check of the names the body uses
        // against what the unit provides reads that state.
        let suspended = crate::parser::unit_state::suspend();
        // The parser's tree is lowered for the compiler as the whole unit's
        // is (`parse_compilation_unit_of`); the phaser alone needs nothing of
        // the rest of the unit to lower, since a closed body names none of it.
        let lowered = crate::rakuast::frontend::finish_unit(vec![begin.clone()])
            .map(|lowered| Self::begin_declaration_as_assignment(lowered, declares.as_deref()));
        let closed = match lowered.as_deref() {
            Ok([Stmt::Phaser { body, bare, .. }]) => {
                crate::runtime::begin_prologue::begin_body_core_names(body, *bare, &reach)
            }
            _ => None,
        };
        drop(suspended);
        let (Ok(lowered), Some(closed)) = (lowered, closed) else {
            return BeginOutcome::NotTaken;
        };
        if closed.core.iter().any(|name| crate::parser::unit_provides_name(name))
            || closed.imported.iter().any(|name| crate::parser::unit_declares_name(name))
            || closed.caller.iter().any(|name| crate::parser::unit_declares_name(name))
            // A variable the unit declares is the unit's, whatever the caller
            // has of the same name (ADR-18342 D2).
            || closed.caller.iter().any(|name| crate::parser::unit_declares_var(name))
        {
            return BeginOutcome::NotTaken;
        }
        // The program's own routines it calls, and the ones those call, are
        // installed first, as rakudo has installed each by the time its parser
        // goes on (ADR-20166 slice 4); the unit adopts them
        // (`parse_installed_subs`). Their unit variables are pad containers
        // too. One the install does not take keeps the `BEGIN` in the
        // prologue.
        let mut pad_vars: Vec<String> = closed.unit_vars.clone();
        let mut routines: Vec<(Stmt, Vec<Stmt>)> = Vec::new();
        let mut pending: Vec<String> = closed.unit_subs.clone();
        let mut seen: Vec<String> = Vec::new();
        while let Some(name) = pending.pop() {
            if seen.contains(&name) {
                continue;
            }
            seen.push(name.clone());
            let Some((_, decl)) = unit.subs.iter().find(|(known, _)| known.resolve() == name)
            else {
                return BeginOutcome::NotTaken;
            };
            let Some((lowered, reached)) = Self::analyze_parse_time_sub(decl, &unit_var, &unit_sub)
            else {
                return BeginOutcome::NotTaken;
            };
            for var in reached.unit_vars {
                if !pad_vars.contains(&var) {
                    pad_vars.push(var);
                }
            }
            pending.extend(reached.unit_subs);
            routines.push((decl.clone(), lowered));
        }
        // The imports the body needs, in source order, ahead of it: the `use`
        // statements themselves, whose module is loaded, so running one only
        // imports (a hook module's map is the one its parse-time load
        // recorded for that statement's site).
        let mut program: Vec<Stmt> = uses
            .iter()
            .filter(|u| closed.imported.iter().any(|name| imports_name(u, name)))
            .cloned()
            .collect();
        let suspended = crate::parser::unit_state::suspend();
        if !program.is_empty() {
            match crate::rakuast::frontend::finish_unit(program) {
                Ok(lowered_uses) => program = lowered_uses,
                Err(_) => {
                    drop(suspended);
                    return BeginOutcome::NotTaken;
                }
            }
        }
        program.extend(lowered);
        // Compiled as the prologue compiles it, so a failure is the same
        // `X::Comp::BeginTime` the prologue would raise.
        // The imports it runs ahead of it bind for the program unit only, as
        // its own parse-time imports do (ADR-17558 §7.19).
        let (code, compiled_fns) =
            self.compile_program_fragment(&program, is_ast_unit_parse() || program_nested);
        // Installed in dependency order is not needed: a routine finds another
        // by name when it is called, and all of them are installed by then.
        for (decl, lowered) in &routines {
            if !self.install_lowered_parse_time_sub(ParseKind::Program, decl, lowered) {
                drop(suspended);
                return BeginOutcome::NotTaken;
            }
        }
        // The unit's variables it reaches are its free variables, which the
        // run resolves by name: bind each to its parse-time copy, starting
        // from what an earlier parse-time `BEGIN` left in it.
        let saved: Vec<(String, Option<Value>)> = pad_vars
            .iter()
            .map(|name| {
                let left = if nested && !program_nested {
                    match scope_var(name) {
                        Some(crate::parser::ScopeVarReach::Plain(left)) => left.clone(),
                        // A parameter holds its type object at BEGIN time.
                        Some(crate::parser::ScopeVarReach::Param(type_constraint)) => {
                            Some(Self::param_begin_time_value(type_constraint.as_deref()))
                        }
                        _ => None,
                    }
                } else {
                    unit.vars
                        .iter()
                        .find(|(var, _)| var == name)
                        .and_then(|(_, value)| value.clone())
                };
                let start = if (nested && !program_nested) || is_ast_unit_parse() {
                    left.unwrap_or_else(|| Self::parse_time_var_start(name))
                } else {
                    // The program's unit pad (ADR-20166 §2.1): the variable's
                    // own container, which the unit adopts when it runs (the
                    // parser's replay binds it), so what a closure made here
                    // captures is the variable the program writes.
                    left.unwrap_or_else(|| Self::unit_pad_container(name))
                };
                (name.clone(), self.env.insert(name.clone(), start))
            })
            .collect();
        // A `Str.AST` unit's parse runs inside the caller's frame, which this
        // run must leave as it was: a nested run (ADR-18342 D1). The program's
        // parse has no frame yet.
        // A variable of the frame that called `Str.AST` that lives only in
        // that frame's slot is published by name for the run, which reads
        // and writes it there, and its value goes back into the slot after.
        // The slot is the variable: an env entry of the same name may be stale.
        let published: Vec<(String, usize, bool)> = closed
            .caller
            .iter()
            .filter_map(|name| {
                let slot = self.caller_local_slot(name)?;
                Some((name.clone(), slot, self.env.get(name.as_str()).is_some()))
            })
            .collect();
        for (name, slot, _) in &published {
            let value = self.locals[*slot].clone();
            self.env.insert(name.clone(), value);
        }
        // A `BEGIN` block has its own `$!` and `$/`: what a `try` or a match
        // in it sets does not reach the unit's.
        let saved_specials: Vec<(&str, Option<Value>)> = ["!", "/"]
            .into_iter()
            .map(|name| (name, self.env.get(name).cloned()))
            .collect();
        let result = if is_ast_unit_parse() {
            self.run_nested(&code, &compiled_fns)
        } else {
            self.run_top(&code, &compiled_fns)
        };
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
        for (name, slot, had_env) in published {
            let value = if had_env {
                self.env.get(name.as_str()).cloned()
            } else {
                self.env.remove(&name)
            };
            if let Some(value) = value {
                self.locals[slot] = value;
            }
        }
        let mut left = Vec::with_capacity(saved.len());
        for (name, previous) in saved {
            let value = match previous {
                Some(previous) => self.env.insert(name.clone(), previous),
                None => self.env.remove(&name),
            };
            let value = value.unwrap_or(Value::NIL);
            // A bare `BEGIN my $x = EXPR` declares `$x` with the value `EXPR`
            // gave (ADR-18342 D5); every other variable keeps its pad
            // container, which the unit binds.
            let value = if declares.as_deref() == Some(name.as_str()) {
                value.deref_container()
            } else {
                value
            };
            left.push((name, value));
        }
        drop(suspended);
        // An `exit` in it ends the process here, before the rest of the unit
        // is parsed (rakudo: `BEGIN { plan 1; skip-rest; exit }; 1 +;` reports
        // no syntax error). The parse stops with this error, which the
        // program's run does not report: it sees the exit and finishes.
        if self.control.halted {
            return BeginOutcome::Failed(RuntimeError::new("exit in a parse-time BEGIN"));
        }
        match result {
            Ok(value) if is_ast_unit_parse() => {
                BeginOutcome::RanKept(left, value.filter(|value| !value.is_nil()))
            }
            Ok(value) => BeginOutcome::Ran(
                left,
                value
                    .filter(|_| program_nested)
                    .filter(|value| !value.is_nil()),
            ),
            Err(err) => BeginOutcome::Failed(err),
        }
    }

    /// The variable `begin` declares when it is a bare `BEGIN my $x = EXPR`
    /// (or `@x`, `%x`): a plain `my` with an initializer and nothing else.
    // Cost: O(1).
    fn begin_declared_scalar(begin: &Stmt) -> Option<String> {
        let Stmt::Phaser { bare: true, body, .. } = begin else {
            return None;
        };
        match body.as_slice() {
            [Stmt::VarDecl {
                name,
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                has_initializer: true,
                bind: None,
                constant: None,
                ..
            }] if !name.starts_with('&') => Some(name.clone()),
            _ => None,
        }
    }

    /// `lowered`, the lowered `BEGIN my $x = EXPR` that declares `declares`,
    /// as `BEGIN { $x = EXPR }` (see [`Self::begin_declared_scalar`]).
    // Cost: O(1).
    fn begin_declaration_as_assignment(mut lowered: Vec<Stmt>, declares: Option<&str>) -> Vec<Stmt> {
        let Some(declares) = declares else {
            return lowered;
        };
        if let [Stmt::Phaser { bare, body, .. }] = lowered.as_mut_slice()
            && let [Stmt::VarDecl { name, expr, .. }] = body.as_slice()
            && name == declares
        {
            let assign = Stmt::Assign {
                name: name.clone(),
                expr: expr.clone(),
                op: crate::ast::AssignOp::Assign,
                target_is_sigilless: false,
            };
            *body = vec![assign];
            *bare = false;
        }
        lowered
    }

    /// The slot of the variable `name` (the compiler's name) in the frame that
    /// is running, which called `Str.AST` (ADR-18342 D2).
    // Cost: O(l), l = the frame's locals.
    fn caller_local_slot(&self, name: &str) -> Option<usize> {
        self.running_code()?.locals.iter().rposition(|local| local == name)
    }

    /// What a parameter declared with `type_constraint` holds at BEGIN time:
    /// its nominal type object, `Any` for an untyped one.
    // Cost: O(len(type_constraint)).
    fn param_begin_time_value(type_constraint: Option<&str>) -> Value {
        let base = type_constraint
            .map(|tc| tc.split(['(', '[']).next().unwrap_or(tc))
            .map(|tc| {
                tc.strip_suffix(":D")
                    .or_else(|| tc.strip_suffix(":U"))
                    .or_else(|| tc.strip_suffix(":_"))
                    .unwrap_or(tc)
            })
            .filter(|tc| !tc.is_empty())
            .unwrap_or("Any");
        Value::package(crate::symbol::Symbol::intern(base))
    }

    /// Whether `name` (the compiler's name) is an ordinary variable name: an
    /// identifier after an optional `@`/`%`, not `_`, a placeholder or a
    /// match/error variable, which a block always has of its own.
    // Cost: O(1).
    fn ordinary_var_name(name: &str) -> bool {
        let bare = name.strip_prefix(['@', '%']).unwrap_or(name);
        bare.chars().next().is_some_and(char::is_alphabetic)
    }

    /// The value a plain `my` variable named `name` (the compiler's name:
    /// `x`, `@a`, `%h`) holds before anything is assigned to it.
    // Cost: O(1).
    /// A new unit-pad container for the unit variable `name` (ADR-20166 §2.1),
    /// in its static state: a Scalar cell holding `Any`, an empty `Array` or
    /// `Hash`. An array's or a hash's node is its container: every copy of
    /// the value writes through to it (ADR-16595).
    // Cost: O(1).
    fn unit_pad_container(name: &str) -> Value {
        match name.as_bytes().first() {
            Some(b'@' | b'%') => Self::parse_time_var_start(name),
            _ => Value::container_ref(crate::gc::Gc::new(crate::value::ContainerCell::new(
                Self::parse_time_var_start(name),
            ))),
        }
    }

    fn parse_time_var_start(name: &str) -> Value {
        match name.as_bytes().first() {
            Some(b'@') => Value::real_array(Vec::new()),
            Some(b'%') => Value::hash(crate::value::HashData::default()),
            _ => Value::package(crate::symbol::Symbol::intern("Any")),
        }
    }
}
