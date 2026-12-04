//! Whether a unit-level `BEGIN` can run when the parser reaches it, before the
//! unit's frame exists (ADR-17558 slice 5).
//!
//! The prologue runs a `BEGIN` in the unit's own frame, where it sees the
//! unit's lexicals in their static state, the routines and types the unit
//! declared ahead of it, and the imports of the `use`s before it. At parse time
//! none of that exists yet: the unit is not compiled, and a parse-time `use`
//! has loaded its module without importing it. So a `BEGIN` runs at parse time
//! only when its body reaches none of it. Then running it there is
//! indistinguishable from running it in the prologue, except for its order
//! against the `use`s around it, which is rakudo's.
//!
//! The body is *closed* when, compiled on its own ([`Scan`]):
//!
//! - it has no free lexical but plain `my` variables of the unit's top level
//!   (the caller runs it over parse-time copies of them and replays what it
//!   leaves into the unit's prologue, §7.17), and then makes no closure that
//!   could keep a copy: every other variable it reads or writes it declares
//!   itself, or is a dynamic variable (`%*ENV`), which is looked up at run
//!   time along the callers and in PROCESS, the same at parse time as in the
//!   prologue as long as the unit declares none of that name ahead of the
//!   `BEGIN` (that declaration is a prologue effect, which keeps the `BEGIN`
//!   in the prologue) and the compiler does not bind it (`$*R`, `$*CU`);
//! - every routine it calls is a core one the unit does not redeclare or
//!   import, or one a `use` the parser loaded ahead of it imports (the caller
//!   then runs that import ahead of the `BEGIN`, as the prologue would), and
//!   it calls none by a qualified name;
//! - it cannot reach a name dynamically (`EVAL`, `::($name)`, `CALLER::`);
//! - every type or bare term it names is a core one the unit has not
//!   redeclared or imported;
//! - it declares nothing the unit could see: no routine, package, type, `our`
//!   variable, no `use`, `need`, `import` or `require`, and no `BEGIN` of its
//!   own.

use super::mentions::Mentions;
use super::scan::{Scan, is_core_routine};
use crate::ast::{Expr, Stmt};
use crate::ast_visit::{NameKind, Visit, walk_expr, walk_stmt};

/// What a closed `BEGIN` body uses (see [`begin_body_core_names`]).
pub(crate) struct ClosedBegin {
    /// The core routines, types and terms it names. The unit must provide
    /// none of them (declare or import one of that name ahead of the `BEGIN`)
    /// for the body to be closed.
    pub(crate) core: Vec<String>,
    /// The routines it calls that `imported` answered for: a `use` loaded at
    /// parse time imports them, and the unit must not declare one of them.
    pub(crate) imported: Vec<String>,
    /// The unit's top-level variables it reads or writes (`unit_var` answered
    /// for them), by the compiler's name (`x`, `@a`).
    pub(crate) unit_vars: Vec<String>,
    /// The routines, terms and variables it reaches in the scope that called
    /// `Str.AST` (`caller` answered for them; ADR-18342 D2). The unit must
    /// declare none of them ahead of the `BEGIN`, which would shadow them.
    pub(crate) caller: Vec<String>,
}

/// What the unit provides that a parse-time `BEGIN` may still reach.
pub(crate) struct UnitReach<'a> {
    /// Whether a `use` the parser loaded ahead of the `BEGIN` imports this
    /// routine.
    pub(crate) imported: &'a dyn Fn(&str) -> bool,
    /// Whether this is a plain `my` variable of the unit's top level declared
    /// ahead of the `BEGIN`.
    pub(crate) unit_var: &'a dyn Fn(&str) -> bool,
    /// Whether the scope the unit is compiled in provides this routine
    /// (`&name`), term or variable (the compiler's name): the scope that
    /// called `Str.AST`, which is the unit's outer scope (ADR-18342 D2).
    /// Nothing for the program's own unit, which has no outer scope.
    pub(crate) caller: &'a dyn Fn(&str) -> bool,
    /// Whether the scope the unit is compiled in provides this variable (the
    /// compiler's name), which the unit itself does not declare: `caller`'s
    /// variables (ADR-18342 D2).
    pub(crate) caller_var: &'a dyn Fn(&str) -> bool,
}

/// The names `body`, the body of a unit-level statement-form `BEGIN`, uses,
/// when it reaches nothing of its unit but core names and the routines
/// `imported` accepts (see the module docs); `None` when it reaches more.
// Cost: O(n), n = size of `body` and of the code it compiles to, plus one
// `imported` call per non-core callee.
pub(crate) fn begin_body_core_names(
    body: &[Stmt],
    bare: bool,
    reach: &UnitReach<'_>,
) -> Option<ClosedBegin> {
    let imported = reach.imported;
    // A blockless `BEGIN my $x = ...` declares into the unit's scope.
    let mut escapes = Escapes {
        found: false,
        bare,
    };
    for stmt in body {
        escapes.visit_stmt(stmt);
    }
    if escapes.found {
        return None;
    }
    let mentions = Mentions::of(body);
    if mentions.symbolic || mentions.has_begin || mentions.changes_type {
        return None;
    }
    let mut names = Vec::new();
    let mut imported_names: Vec<String> = Vec::new();
    let mut caller_names: Vec<String> = Vec::new();
    let mut note_caller = |name: String| {
        if !caller_names.contains(&name) {
            caller_names.push(name);
        }
    };
    for (name, kind) in &mentions.names {
        let core = match kind {
            NameKind::SubDecl | NameKind::Decl | NameKind::Attribute => false,
            NameKind::Type => crate::known_types::is_known_type_constraint(name),
            NameKind::Term => {
                crate::known_types::is_known_type_constraint(name)
                    || crate::runtime::Interpreter::is_builtin_function(name)
                    || matches!(name.as_str(), "True" | "False" | "Nil" | "Empty" | "Inf" | "NaN")
            }
            _ => continue,
        };
        if !core {
            // A routine an earlier parse-time `use` imports, named as a term
            // (`done-testing`).
            if matches!(kind, NameKind::Term) && imported(name) {
                if !imported_names.contains(name) {
                    imported_names.push(name.clone());
                }
                continue;
            }
            // A routine or term of the scope that called `Str.AST`.
            if matches!(kind, NameKind::Term | NameKind::Type) && (reach.caller)(name) {
                note_caller(name.clone());
                continue;
            }
            return None;
        }
        names.push(name.clone());
    }
    let scan = Scan::of(body);
    if scan.reflective {
        return None;
    }
    let mut unit_vars = Vec::new();
    for free in scan.free() {
        // A dynamic variable is looked up at run time, along the callers and
        // then in PROCESS, which are the same at parse time as in the
        // prologue, unless the unit declares it (a prologue effect, which
        // keeps this `BEGIN` in the prologue) or the compiler binds it.
        match crate::parser::dynamic_var_key(free.as_str()) {
            Some(key) if !COMPILE_TIME_DYNAMICS.contains(&key.as_str()) => {}
            Some(_) => return None,
            None if (reach.unit_var)(free.as_str()) => unit_vars.push(free.resolve()),
            // A variable of the scope that called `Str.AST`: the run reads
            // and writes it there, by name.
            None if (reach.caller_var)(free.as_str()) => note_caller(free.resolve()),
            None => return None,
        }
    }
    // A closure made over a parse-time copy would keep the copy, not the
    // unit's variable.
    if !unit_vars.is_empty() && makes_closure(body) {
        return None;
    }
    for callee in &scan.callees {
        if crate::sym_in!(*callee, "require" | "EVAL" | "EVALFILE") {
            return None;
        }
        if is_core_routine(*callee) {
            names.push(callee.resolve());
        } else if imported(callee.as_str()) {
            let name = callee.resolve();
            if !imported_names.contains(&name) {
                imported_names.push(name);
            }
        } else if (reach.caller)(callee.as_str()) {
            note_caller(callee.resolve());
        } else {
            return None;
        }
    }
    Some(ClosedBegin {
        core: names,
        imported: imported_names,
        unit_vars,
        caller: caller_names,
    })
}

/// The dynamic variables the compile of the unit binds for its BEGIN-time
/// code (the resolver, the compunit, the grammar): a `BEGIN` that reads one
/// needs the compile it belongs to. `$*REPO` is the unit's module search
/// chain, which its `use lib`s extend at their prologue positions.
/// `$*PACKAGE` is the package being compiled, which the compile binds while
/// it runs the `BEGIN`s of a package body.
const COMPILE_TIME_DYNAMICS: &[&str] = &[
    "$*R", "$*CU", "$*W", "$*LANG", "%*LANG", "$*REPO", "$*PACKAGE",
];

/// Finds what a `BEGIN` body could declare into, or load for, its unit.
struct Escapes {
    found: bool,
    /// The phaser has no block: any variable it declares is the unit's.
    bare: bool,
}

impl<'ast> Visit<'ast> for Escapes {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.found |= matches!(
            stmt,
            Stmt::Use { .. }
                | Stmt::No { .. }
                | Stmt::Need { .. }
                | Stmt::Import { .. }
                | Stmt::Package { .. }
                | Stmt::ClassDecl { .. }
                | Stmt::VarDecl { is_our: true, .. }
        ) || (self.bare && matches!(stmt, Stmt::VarDecl { .. }));
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        if !self.found {
            walk_expr(self, expr);
        }
    }
}

/// Whether `body` makes a closure (a block, a pointy block, an anonymous
/// routine, a WhateverCode) anywhere.
// Cost: O(n), n = size of `body`.
fn makes_closure(body: &[Stmt]) -> bool {
    let mut finder = ClosureFinder { found: false };
    for stmt in body {
        finder.visit_stmt(stmt);
    }
    finder.found
}

struct ClosureFinder {
    found: bool,
}

impl<'ast> Visit<'ast> for ClosureFinder {
    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        self.found |= matches!(stmt, Stmt::SubDecl { .. });
        if !self.found {
            walk_stmt(self, stmt);
        }
    }

    fn visit_expr(&mut self, expr: &'ast Expr) {
        self.found |= matches!(
            expr,
            Expr::Block(_)
                | Expr::AnonSub { .. }
                | Expr::AnonSubParams { .. }
                | Expr::Lambda { .. }
                | Expr::WhateverCurry(..)
        );
        if !self.found {
            walk_expr(self, expr);
        }
    }
}
