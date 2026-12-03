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
    /// Whether the innermost parse with a loader on this thread is the
    /// program's own (`run`, `-c`), rather than a module's compile, an `EVAL`
    /// or a `Str.AST`: only the program's unit-level `BEGIN`s run at parse
    /// time for now.
    static PROGRAM_PARSE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// Whether the innermost parse with a loader on this thread is a
    /// `Str.AST` unit's (ADR-18342 D1): its unit-level `BEGIN`s run at parse
    /// time too, and the tree keeps each one, marked as run (D3).
    static AST_UNIT_PARSE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
    /// Whether the innermost parse with a loader on this thread is a module's
    /// own compile: a package of it whose body ran a declarator slang action
    /// composes when the parser closes it, as the program's does (ADR-19959
    /// slice 4).
    static MODULE_PARSE: std::cell::Cell<bool> = const { std::cell::Cell::new(false) };
}

/// The kind of a parse with a loader: what its parse-time effects reach.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(crate) enum ParseKind {
    /// The program's own unit (`run`, `-c`).
    Program,
    /// A module's own compile.
    Module,
    /// Anything else: an `EVAL`, a `CompUnit` compile.
    Other,
}

/// Run `parse` with [`PROGRAM_PARSE`] and [`MODULE_PARSE`] set for `kind`,
/// restoring them after. It is not a `Str.AST` unit's parse (a module the
/// unit loads is compiled as itself).
// Cost: O(1) besides `parse`.
pub(crate) fn with_parse_kind<T>(kind: ParseKind, parse: impl FnOnce() -> T) -> T {
    let saved = PROGRAM_PARSE.with(|flag| flag.replace(kind == ParseKind::Program));
    let saved_module = MODULE_PARSE.with(|flag| flag.replace(kind == ParseKind::Module));
    let saved_ast = AST_UNIT_PARSE.with(|flag| flag.replace(false));
    let result = parse();
    AST_UNIT_PARSE.with(|flag| flag.set(saved_ast));
    MODULE_PARSE.with(|flag| flag.set(saved_module));
    PROGRAM_PARSE.with(|flag| flag.set(saved));
    result
}

/// Run `parse`, a `Str.AST` unit's parse, with [`AST_UNIT_PARSE`] set.
// Cost: O(1) besides `parse`.
pub(crate) fn with_ast_unit_parse<T>(parse: impl FnOnce() -> T) -> T {
    let saved = PROGRAM_PARSE.with(|flag| flag.replace(false));
    let saved_module = MODULE_PARSE.with(|flag| flag.replace(false));
    let saved_ast = AST_UNIT_PARSE.with(|flag| flag.replace(true));
    let result = parse();
    AST_UNIT_PARSE.with(|flag| flag.set(saved_ast));
    MODULE_PARSE.with(|flag| flag.set(saved_module));
    PROGRAM_PARSE.with(|flag| flag.set(saved));
    result
}

/// Whether the parse in progress is a `Str.AST` unit's (see
/// [`AST_UNIT_PARSE`]).
// Cost: O(1).
pub(crate) fn is_ast_unit_parse() -> bool {
    AST_UNIT_PARSE.with(std::cell::Cell::get)
}

/// Whether the parse in progress is a module's own compile, on the program
/// interpreter's thread (not the slang activation interpreter's).
// Cost: O(1).
pub(crate) fn is_module_parse() -> bool {
    MODULE_PARSE.with(std::cell::Cell::get)
        && std::thread::current().name()
            != Some(crate::runtime::slang_activation::ACTIVATION_THREAD_NAME)
}

/// Whether the parse in progress is the program's own unit, on the program
/// interpreter's thread (not the slang activation interpreter's).
// Cost: O(1).
pub(crate) fn is_program_parse() -> bool {
    PROGRAM_PARSE.with(std::cell::Cell::get)
        && std::thread::current().name()
            != Some(crate::runtime::slang_activation::ACTIVATION_THREAD_NAME)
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
        if nested && !is_ast_unit_parse() {
            return BeginOutcome::NotTaken;
        }
        let uses = unit.uses;
        let imports_name = |use_stmt: &Stmt, name: &str| {
            matches!(use_stmt, Stmt::Use { imports, .. } if imports.iter().any(|i| i == name))
        };
        let imported = |name: &str| uses.iter().any(|u| imports_name(u, name));
        // `BEGIN my $x = EXPR` declares `$x` in the unit (ADR-18342 D5): it
        // runs as `BEGIN { $x = EXPR }` over a unit variable `$x`, and what it
        // leaves is that variable's value.
        let declares = Self::begin_declared_scalar(begin);
        // A nested one reaches none of the unit's variables: a variable of an
        // enclosing block, routine or package holds no value before the unit
        // runs, and a top-level one's left value would be written where the
        // `BEGIN` stands, not where the variable is (it stays in the tree).
        let unit_var = |name: &str| {
            !nested
                && (unit.vars.iter().any(|(var, _)| var == name)
                    || declares.as_deref() == Some(name))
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
        // A nested `BEGIN` reaches none of the caller's variables: the parser
        // does not know what its enclosing scopes (a routine's parameters, a
        // block's `my`s) declare. (One the unit declares at its top level is
        // checked below, against the parser's state.)
        let caller_var = |name: &str| {
            !nested && (self.env.get(name).is_some() || self.caller_local_slot(name).is_some())
        };
        let reach = crate::runtime::begin_prologue::UnitReach {
            imported: &imported,
            unit_var: &unit_var,
            caller: &caller,
            caller_var: &caller_var,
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
        let (code, compiled_fns) = self.compile_program_fragment(&program);
        // The unit's variables it reaches are its free variables, which the
        // run resolves by name: bind each to its parse-time copy, starting
        // from what an earlier parse-time `BEGIN` left in it.
        let saved: Vec<(String, Option<Value>)> = closed
            .unit_vars
            .iter()
            .map(|name| {
                let start = unit
                    .vars
                    .iter()
                    .find(|(var, _)| var == name)
                    .and_then(|(_, value)| value.clone())
                    .unwrap_or_else(|| Self::parse_time_var_start(name));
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
        let result = if is_ast_unit_parse() {
            self.run_nested(&code, &compiled_fns)
        } else {
            self.run_top(&code, &compiled_fns)
        };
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
            left.push((name, value.unwrap_or(Value::NIL)));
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
            Ok(_) if is_ast_unit_parse() => BeginOutcome::RanKept(left),
            Ok(_) => BeginOutcome::Ran(left),
            Err(err) => BeginOutcome::Failed(err),
        }
    }

    /// The scalar `begin` declares when it is a bare `BEGIN my $x = EXPR`: a
    /// plain `my` with an initializer and nothing else.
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
            }] if !name.starts_with(['@', '%', '&']) => Some(name.clone()),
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

    /// The value a plain `my` variable named `name` (the compiler's name:
    /// `x`, `@a`, `%h`) holds before anything is assigned to it.
    // Cost: O(1).
    fn parse_time_var_start(name: &str) -> Value {
        match name.as_bytes().first() {
            Some(b'@') => Value::real_array(Vec::new()),
            Some(b'%') => Value::hash(crate::value::HashData::default()),
            _ => Value::package(crate::symbol::Symbol::intern("Any")),
        }
    }
}
