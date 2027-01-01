//! The unit-level BEGIN prologue (ADR-0134, slices 1 to 3).
//!
//! Rakudo runs a `BEGIN` block as soon as the parser reaches its end, before
//! any run-time code of the compilation unit. The block sees every lexical in
//! its *static* state: declared, but with no run-time initializer applied.
//! mutsu parses a whole unit before running it, so it gets the same order by
//! moving the unit's BEGIN-time effects to the head of the unit, in source
//! order. The effects then run first, in the unit's own frame, and share its
//! lexical slots. No second environment exists to keep in sync.
//!
//! [`take_unit_prologue`] performs that split on a unit's top-level statement
//! list. Everything up to and including the last top-level BEGIN-time effect
//! is partitioned into two parts:
//!
//! - the **prologue**, which holds the `BEGIN` phasers themselves, the
//!   declarations a BEGIN can observe (`use`, routines, packages, types,
//!   `constant`), and the *static* half of each variable declaration;
//! - the **run-time remainder**: every other statement, plus the initializer
//!   of each split variable declaration as an assignment at its original
//!   position.
//!
//! A `use` (other than a positional pragma such as `use strict`) and a
//! `constant` are BEGIN-time effects too (slice 3), so the bound reaches the
//! last of them as well. Statements after the last effect are left as they
//! are. No effect observes them, so moving them would only change run-time
//! order without gaining anything.
//!
//! A class or package declaration moves without its body's run-time
//! statements: those stay at the declaration's position ([`package_body`]).
//! Rakudo composes the class at BEGIN time but runs `class A { say 2 }`'s
//! `say` at run time.
//!
//! BEGINs nested inside a top-level statement, and value-form BEGINs, are
//! lifted into the prologue by [`nested`] ahead of that statement.

mod destructure;
mod expr_type_decls;
mod nested;
pub(crate) use nested::{
    ClosedBegin, UnitReach, begin_body_core_names, closed_scope_token, closure_captures_any,
};
mod nested_exports;
mod package_body;
mod package_phasers;
mod package_replays;
mod parameterizations;
pub(in crate::runtime) use parameterizations::mentions_bound;
mod trait_begins;
mod use_if;

use crate::ast::{Expr, PhaserKind, Stmt};
use std::collections::HashSet;
pub(crate) use use_if::if_condition_slot;
pub(crate) use nested::var_traits::{lift_package_var_traits, lift_unit_var_traits};
use use_if::{if_condition_check, next_if_condition_slot};

/// Split `stmts` (one compilation unit's top level) into its BEGIN prologue and
/// run-time remainder, as described in the module docs. The prologue is
/// returned, and `stmts` is left holding the remainder. If the unit has no
/// BEGIN-time effect, the prologue is empty and `stmts` is
/// untouched.
pub(crate) fn take_unit_prologue(stmts: &mut Vec<Stmt>, is_eval: bool) -> Vec<Stmt> {
    take_unit_prologue_as(stmts, is_eval, false)
}

/// [`take_unit_prologue`], for a module unit when `module` is set. A unit with
/// a CHECK phaser declares its packages, and a module all its types, in the
/// prologue: a CHECK runs at the end of the unit's compilation, when every type
/// it declares exists (#21909, #23893).
fn take_unit_prologue_as(stmts: &mut Vec<Stmt>, is_eval: bool, module: bool) -> Vec<Stmt> {
    crate::compiler::make_core_named_types_lexical(stmts);
    crate::compiler::make_repeated_constants_lexical(stmts);
    // The remainder does not hold the `unit module` line of its types.
    crate::compiler::resolve_module_variable(stmts);
    // A nested routine's user traits run at BEGIN time (#22290).
    trait_begins::add_trait_begins(stmts);
    // A class declared in term position is a BEGIN-time declaration too.
    expr_type_decls::lift_expr_type_decls(stmts);
    // So is the parameterization of a class with its own `^parameterize`.
    parameterizations::lift_parameterizations(stmts);
    // Lift the BEGINs nested in each top-level statement first (slice 2):
    // each lifted effect joins the prologue just ahead of its statement.
    if is_eval {
        value_tail_begin(stmts);
    }
    let unit_names = unit_lexical_names(stmts);
    let mut unit = nested::UnitContext { strict_off: false, is_eval };
    let mut lifted = nested::Lifted::default();
    let mut effects: Vec<Vec<Stmt>> = Vec::with_capacity(stmts.len());
    let mut package_effects: Vec<Vec<Stmt>> = Vec::with_capacity(stmts.len());
    // The compile-time composition of the `our` types declared in each
    // statement's code (#10494) is a BEGIN-time effect too. It is collected
    // after the lift, so a type declared in a lifted BEGIN registers there
    // alone.
    let mut type_shells: Vec<Vec<Stmt>> = Vec::with_capacity(stmts.len());
    // The INIT and CHECK phasers of each type or package declaration move out
    // ahead of it (#10552). One that re-enters its package makes the
    // declaration a BEGIN-time effect, so the package is composed by then.
    let mut moved_slots = Vec::new();
    let mut moved_phasers: Vec<Vec<Stmt>> = Vec::with_capacity(stmts.len());
    let mut composed_early: Vec<bool> = Vec::with_capacity(stmts.len());
    let mut seen_runtime_stmt = false;
    for stmt in stmts.iter_mut() {
        let composes_after_runtime = seen_runtime_stmt && composes_roles(stmt);
        seen_runtime_stmt |= !crate::compiler::Compiler::runs_no_user_code(stmt);
        let mut moved = package_phasers::Moved::default();
        package_phasers::move_package_phasers(stmt, &mut moved);
        moved_slots.append(&mut moved.slots);
        let before = lifted.effects.len();
        lifted
            .effects
            .extend(package_replays::take_bindings(stmt, &unit_names));
        nested::lift_in_stmt(stmt, &unit_names, unit, &mut lifted);
        // The phasers nested code gave up because they read a lexical of it
        // (#10562) follow the ones moved out of a declaration.
        moved.phasers.append(&mut lifted.phasers);
        composed_early.push(
            moved.needs_prologue
                || std::mem::take(&mut lifted.needs_prologue)
                || composes_after_runtime,
        );
        moved_phasers.push(moved.phasers);
        if let Some(off) = strict_pragma(stmt) {
            unit.strict_off = off;
        }
        let mut stmt_effects = lifted.effects.split_off(before);
        // A BEGIN of a package's routine follows the declaration it re-enters
        // (#10328).
        package_effects.push(std::mem::take(&mut lifted.package_effects));
        let mut shells = crate::compiler::nested_type_decls(stmt);
        // The traits of a type run between the BEGINs around it.
        for traited in std::mem::take(&mut lifted.traited_types).into_iter().rev() {
            if let Some(shell) = shells.iter().position(|shell| {
                (shell.packages.is_empty() || traited.decl_id != 0)
                    && type_decl_id(&shell.decl) == Some(traited.decl_id)
            }) {
                let shell = shells.remove(shell);
                if !traited.declared_early {
                    let at = traited.effects_ahead - before;
                    stmt_effects.splice(at..at, lifted.place_shells(vec![shell]));
                }
            }
        }
        effects.push(stmt_effects);
        type_shells.push(lifted.place_shells(shells));
    }
    let decls = lifted.decls;
    // A `use` and a `constant` are BEGIN-time effects on their own (slice 3),
    // so the prologue reaches the last of them too.
    let trait_parents = DeferredTraitParents::scan(stmts);
    let last_effect = stmts
        .iter()
        .rposition(|stmt| is_begin_time_effect(stmt) || trait_parents.names_trait(stmt));
    let last_lifted = effects
        .iter()
        .zip(&package_effects)
        .rposition(|(before, after)| !before.is_empty() || !after.is_empty());
    let last_shell = type_shells.iter().rposition(|shells| !shells.is_empty());
    let last_composed = composed_early.iter().rposition(|early| *early);
    // A program's own types are hoisted; what its packages hold is not.
    let last_type_for_check = unit_has_check(stmts, &moved_phasers)
        .then(|| {
            stmts.iter().rposition(|stmt| {
                matches!(stmt, Stmt::Package { .. })
                    || holds_types(stmt)
                    || module && is_type_declaration(stmt)
            })
        })
        .flatten();
    let Some(last) = last_effect
        .max(last_lifted)
        .max(last_shell)
        .max(last_composed)
        .max(last_type_for_check)
    else {
        // No prologue: the moved phasers still precede their declarations, and
        // the cells and slots they read are declared ahead of them.
        let mut out = moved_slots;
        out.extend(decls);
        for (stmt, phasers) in std::mem::take(stmts).into_iter().zip(moved_phasers) {
            out.extend(phasers);
            out.push(stmt);
        }
        *stmts = out;
        return Vec::new();
    };
    // An EVAL'd unit's value is its last statement's. A trailing `constant`
    // or `enum` moves into the prologue whole, so the run-time remainder would end on
    // an earlier statement; it ends on a read of what it declares.
    let tail_read = if is_eval {
        crate::ast::last_value_stmt_index(stmts, crate::ast::TailSkip::Markers)
            .filter(|&i| i <= last)
            .and_then(|i| declared_value_read(&stmts[i]))
    } else {
        None
    };
    let mut tail = Vec::new();
    for (stmt, phasers) in stmts
        .split_off(last + 1)
        .into_iter()
        .zip(moved_phasers.split_off(last + 1))
    {
        tail.extend(phasers);
        tail.push(stmt);
    }
    let mut prologue = moved_slots;
    prologue.extend(decls);
    let mut rest = Vec::new();
    for ((((stmt, stmt_effects), late_effects), shells), phasers) in std::mem::take(stmts)
        .into_iter()
        .zip(effects)
        .zip(package_effects)
        .zip(type_shells)
        .zip(moved_phasers)
    {
        // A moved INIT or CHECK is a run-time statement of the unit, which the
        // unit's phaser reordering puts in place. It goes ahead of the
        // statement's line marker, which `partition_stmt` carries along.
        let at = rest.len() - usize::from(matches!(rest.last(), Some(Stmt::SetLine(..))));
        rest.splice(at..at, phasers);
        // Their errors name the statement's line.
        if !stmt_effects.is_empty()
            && let Some(line @ Stmt::SetLine(..)) = rest.last()
        {
            prologue.push(line.clone());
        }
        prologue.extend(stmt_effects);
        partition_stmt(stmt, &mut prologue, &mut rest);
        // After the statement's own declaration part: a class whose methods
        // declare the nested types is registered by then.
        prologue.extend(shells);
        prologue.extend(late_effects);
    }
    rest.extend(tail);
    if let Some(read) = tail_read {
        rest.push(read);
    }
    *stmts = rest;
    prologue
}

/// An EVAL'd unit ending in a `BEGIN` block has the block's value (#12900).
/// The statement form moves into the prologue and leaves no value behind; the
/// expression form `(BEGIN { ... })` runs there too but yields its value in
/// place, so the tail is rewritten to it. A `BEGIN` that declares into the unit
/// (`BEGIN my int $x = 5`) keeps its form and is followed by a read of what it
/// declares.
// Cost: O(n), n = statements of the unit.
fn value_tail_begin(stmts: &mut Vec<Stmt>) {
    let Some(i) = crate::ast::last_value_stmt_index(stmts, crate::ast::TailSkip::Markers) else {
        return;
    };
    if let Some(read) = declared_by_begin(&stmts[i]) {
        stmts.insert(i + 1, Stmt::Expr(read));
        return;
    }
    if let Stmt::Phaser {
        kind: PhaserKind::Begin,
        body,
        condition: None,
        ..
    } = &mut stmts[i]
    {
        let mut body = std::mem::take(body);
        if let [Stmt::VarDecl { name, constant: None, .. }] = body.as_slice() {
            let read = crate::ast::temporize::variable_expr(name);
            body.push(Stmt::Expr(read));
        }
        stmts[i] = Stmt::Expr(Expr::Grouped(Box::new(Expr::PhaserExpr {
            kind: PhaserKind::Begin,
            body,
        })));
    }
}

/// The value of a blockless `BEGIN` whose statement is a declaration of
/// variables: the variable, or the list of them.
// Cost: O(v), v = the variables it declares.
fn declared_by_begin(stmt: &Stmt) -> Option<Expr> {
    let Stmt::Phaser {
        kind: PhaserKind::Begin,
        body,
        condition: None,
        bare: true,
        ..
    } = stmt
    else {
        return None;
    };
    let read = |name: &str| crate::ast::temporize::variable_expr(name);
    match body.as_slice() {
        // A native variable is zero again after the `BEGIN`, whose own value
        // is what it stored: the parser's replay ends in it.
        [Stmt::VarDecl { type_constraint: Some(ty), .. }, .., Stmt::Expr(stored @ Expr::Literal(_))]
            if crate::native_types::is_native_type_name(ty) =>
        {
            Some(stored.clone())
        }
        [Stmt::VarDecl { name, constant: None, .. }] => Some(read(name)),
        [Stmt::Ast(node)] => match node.as_ref() {
            crate::ast::parsed::ParsedStmt::SignatureDecl(decl) => Some(Expr::ArrayLiteral(
                decl.vars.iter().map(|var| read(&var.name)).collect(),
            )),
            _ => None,
        },
        _ => None,
    }
}

/// A statement that reads the value of the declaration `stmt`, a constant or
/// an enum (its map), or `None` when `stmt` is neither.
// Cost: O(1).
fn declared_value_read(stmt: &Stmt) -> Option<Stmt> {
    if let Stmt::EnumDecl { name, .. } = stmt {
        if name.as_str().is_empty() {
            return None;
        }
        return Some(Stmt::Expr(Expr::MethodCall {
            target: Box::new(Expr::BareWord(name.resolve())),
            name: crate::symbol::Symbol::intern("enums"),
            args: Vec::new(),
            modifier: None,
            quoted: false,
            sugar: false,
        }));
    }
    let Stmt::VarDecl { name, constant, .. } = stmt else {
        return None;
    };
    if constant.is_none() {
        return None;
    }
    let read = match name.as_bytes().first()? {
        b'@' => Expr::ArrayVar(name[1..].to_string()),
        b'%' => Expr::HashVar(name[1..].to_string()),
        b'&' | b'$' => return None,
        // `constant $m`: the parser strips the sigil from the name.
        _ if *constant == Some(crate::ast::ConstantSigil::Scalar) => Expr::Var(name.clone()),
        _ => Expr::BareWord(name.clone()),
    };
    Some(Stmt::Expr(read))
}

/// Whether `stmt` is a class declaration that composes a role. Rakudo composes
/// it at BEGIN time and runs the role's body then, once, over the unit's
/// lexicals in their static state; a declaration after a run-time statement
/// therefore joins the prologue, rather than being shelled ahead of the
/// mainline and composed again in place (#10667).
// Cost: O(b), b = statements in the class body.
fn composes_roles(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::ClassDecl {
            is_lexical: false,
            is_unit: false,
            name_expr: None,
            body,
            does_parents,
            ..
        } if !does_parents.is_empty()
            || body.iter().any(|s| matches!(s, Stmt::DoesDecl { .. }))
    )
}

/// What a statement does to `strict`: `Some(true)` for `no strict`,
/// `Some(false)` for `use strict`, `None` for any other statement.
fn strict_pragma(stmt: &Stmt) -> Option<bool> {
    match stmt {
        Stmt::No { module, arg: None } if module == "strict" => Some(true),
        Stmt::Use {
            module,
            condition: None,
            ..
        } if module == "strict" => Some(false),
        _ => None,
    }
}

/// The lexical names a unit declares at its top level, in `VarDecl` naming
/// (`x`, `@a`, `&f`). A lifted BEGIN may read these, because the prologue runs
/// in the unit's frame.
///
/// A blockless phaser (`BEGIN my $u = 1`) declares into the unit too (#17567).
///
/// A `unit module` body is not looked into: a BEGIN in a package body is never
/// lifted (see `nested::walk`), so no lifted BEGIN reads its lexicals.
// Cost: O(n), n = number of statements in the unit's own scope, blockless
// phaser bodies included.
fn unit_lexical_names(stmts: &[Stmt]) -> HashSet<String> {
    let mut names = HashSet::new();
    let blockless_decls = crate::ast::scope_members(stmts).filter_map(|stmt| match stmt {
        Stmt::Phaser {
            body, bare: true, ..
        } => Some(crate::ast::scope_members(body)),
        _ => None,
    });
    for stmt in crate::ast::scope_members(stmts).chain(blockless_decls.flatten()) {
        match stmt {
            Stmt::VarDecl { name, .. } => {
                names.insert(name.clone());
            }
            Stmt::SubDecl { name, .. } => {
                names.insert(format!("&{}", name.resolve()));
            }
            _ => {}
        }
    }
    names
}

/// Give every exported declaration nested in a unit's code a BEGIN-time
/// registration at the statement that contains it (#10543). Runs once per
/// unit, ahead of its first [`take_unit_prologue`]: a second run would lift
/// the same declarations again.
// Cost: O(n), n = size of the unit's AST.
pub(crate) fn lift_nested_exports(stmts: &mut Vec<Stmt>) {
    nested_exports::lift_nested_exports(stmts);
}

/// Whether a unit runs a CHECK phaser: one of its top-level statements, or
/// one moved out of its code (a method's CHECK that reads the method's
/// lexicals, a package body's).
// Cost: O(n), n = size of the top-level statements and the moved phasers.
fn unit_has_check(stmts: &[Stmt], moved_phasers: &[Vec<Stmt>]) -> bool {
    struct FindCheck(bool);
    impl<'ast> crate::ast_visit::Visit<'ast> for FindCheck {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if matches!(stmt, Stmt::Phaser { kind: PhaserKind::Check, .. }) {
                self.0 = true;
            } else if !self.0 {
                crate::ast_visit::walk_stmt(self, stmt);
            }
        }
        fn visit_expr(&mut self, expr: &'ast Expr) {
            if matches!(expr, Expr::PhaserExpr { kind: PhaserKind::Check, .. }) {
                self.0 = true;
            } else if !self.0 {
                crate::ast_visit::walk_expr(self, expr);
            }
        }
    }
    let top = stmts.iter().any(|stmt| {
        matches!(stmt, Stmt::Phaser { kind: PhaserKind::Check, .. })
    });
    top || {
        let mut find = FindCheck(false);
        for stmt in moved_phasers.iter().flatten() {
            crate::ast_visit::Visit::visit_stmt(&mut find, stmt);
        }
        find.0
    }
}

/// Whether `stmt` is a class with types or packages of its own
/// (`class Outer { class Inner { } }`), which exist once its body ran.
// Cost: O(b), b = the statements of the body.
fn holds_types(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::ClassDecl { body, .. }
        if body.iter().any(|inner| matches!(inner, Stmt::Package { .. }) || is_type_declaration(inner)))
}

/// The `decl_id` of a type declaration.
// Cost: O(1).
fn type_decl_id(stmt: &Stmt) -> Option<u64> {
    match stmt {
        Stmt::ClassDecl { decl_id, .. }
        | Stmt::RoleDecl { decl_id, .. }
        | Stmt::EnumDecl { decl_id, .. }
        | Stmt::SubsetDecl { decl_id, .. } => Some(*decl_id),
        _ => None,
    }
}

/// Whether the type declaration `stmt` may have a trait for the user's
/// `trait_mod:<is>`: a lowercase parent may be one.
// Cost: O(p), p = parents.
fn may_have_type_traits(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::ClassDecl {
            custom_traits,
            parents,
            ..
        } => {
            !custom_traits.is_empty()
                || parents
                    .iter()
                    .any(|parent| parent.starts_with(|c: char| c.is_lowercase()))
        }
        // `role R is foo` keeps the name as a parent among its statements.
        Stmt::RoleDecl {
            custom_traits,
            body,
            ..
        } => {
            !custom_traits.is_empty()
                || body.iter().any(|member| {
                    matches!(member, Stmt::DoesDecl { name, from_is: true, .. }
                        if name.as_str().starts_with(|c: char| c.is_lowercase()))
                })
        }
        Stmt::EnumDecl { custom_traits, .. } | Stmt::SubsetDecl { custom_traits, .. } => {
            !custom_traits.is_empty()
        }
        _ => false,
    }
}

/// Whether `stmt` is a declaration that declares a type (a class, role, enum
/// or subset), alone or with its export marker.
// Cost: O(n), n = size of `stmt`.
fn is_type_declaration(stmt: &Stmt) -> bool {
    struct FindType(bool);
    impl<'ast> crate::ast_visit::Visit<'ast> for FindType {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if matches!(
                stmt,
                Stmt::ClassDecl { .. }
                    | Stmt::RoleDecl { .. }
                    | Stmt::EnumDecl { .. }
                    | Stmt::SubsetDecl { .. }
            ) {
                self.0 = true;
            } else if !self.0 && is_begin_time_stmt(stmt) {
                crate::ast_visit::walk_stmt(self, stmt);
            }
        }
        fn visit_expr(&mut self, _expr: &'ast Expr) {}
    }
    let mut find = FindType(false);
    crate::ast_visit::Visit::visit_stmt(&mut find, stmt);
    find.0
}

/// Put a compilation unit's BEGIN prologue at its head. This is the whole of
/// the reordering a module's top level gets; the mainline and EVAL get it as
/// part of `phasers::reorder_phasers`. Returns the prologue's length.
pub(crate) fn order_unit(stmts: &mut Vec<Stmt>) -> usize {
    crate::ast::prefix_phaser_decls::hoist(stmts);
    lift_nested_exports(stmts);
    // A trailing `FIRST` statement gives its block a value (#23004).
    crate::ast::first_tail::hoist_tail_first_below(stmts);
    let mut prologue = take_unit_prologue_as(stmts, false, true);
    let prologue_len = prologue.len();
    if prologue_len > 0 {
        prologue.append(stmts);
        *stmts = prologue;
    }
    crate::runtime::twin_routines::separate(stmts);
    prologue_len
}

/// Mark where a module's compile phase ends (`Stmt::RunCheckCode`): after its
/// last top-level CHECK phaser. The closures `$*CU.add-check-code` queued run
/// there, and a `$*CU` its CHECK phase rewrote is what the rest of the module
/// runs from, as for the main unit (`run.rs`) and an EVAL. A module with no
/// CHECK phaser gets no marker: a marker after a mere BEGIN prologue (its
/// `use` lines) made Red's `unit role Red::Driver::Cache` lose the candidates
/// of the `database` it imports (Red t/021; the underlying role-import bug
/// is #17962).
/// Returns the prologue's length, which grows when the marker lands in it.
// Cost: O(s), s = top-level statements of the module.
pub(crate) fn insert_module_run_check_code(stmts: &mut Vec<Stmt>, prologue_len: usize) -> usize {
    let last_check = stmts.iter().rposition(|stmt| {
        matches!(
            stmt,
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Check,
                ..
            }
        )
    });
    if let Some(last) = last_check {
        stmts.insert(last + 1, Stmt::RunCheckCode);
        if last < prologue_len {
            return prologue_len + 1;
        }
    }
    prologue_len
}

/// Separate package-body run-time statements from their declarations without
/// changing the unit's statement order.
pub(crate) fn split_package_bodies(stmts: &mut Vec<Stmt>) {
    package_body::split_unit_bodies(stmts);
}

// ast-walkers: allow -- a transform: moves statements into the prologue
fn partition_stmt(stmt: Stmt, prologue: &mut Vec<Stmt>, rest: &mut Vec<Stmt>) {
    let stmt = match stmt {
        Stmt::Use {
            module,
            arg,
            tags,
            condition: Some(condition),
            if_imports,
            imports,
            site,
        } => {
            let slot = next_if_condition_slot(prologue);
            prologue.extend(if_condition_check(*condition, &slot));
            Stmt::Use {
                module,
                arg,
                tags,
                condition: Some(Box::new(Expr::Var(slot))),
                if_imports,
                imports,
                site,
            }
        }
        other => other,
    };
    if is_begin_time_stmt(&stmt) && !is_positional_pragma(&stmt) {
        let declared_class = match &stmt {
            Stmt::ClassDecl { name, .. } => Some(name.to_string()),
            _ => None,
        };
        // Carry the line marker with the statement, so an error raised in the
        // prologue still names the statement's own line.
        if let Some(line @ Stmt::SetLine(..)) = rest.last() {
            prologue.push(line.clone());
        }
        // A class or package body keeps its run-time statements in place.
        let (stmt, runtime) = package_body::split_package_decl(stmt);
        prologue.push(stmt);
        rest.extend(runtime);
        // The class declaration's value is its type object. It now runs in
        // the prologue, so read that value at the declaration's old position.
        if let Some(name) = declared_class {
            rest.push(Stmt::Expr(Expr::Var(name)));
        }
        return;
    }
    if let Some((static_decl, assign)) = crate::runtime::phasers::split_var_decl(&stmt) {
        prologue.push(static_decl);
        rest.extend(assign);
        return;
    }
    // `my \s = 1`: a routine the prologue takes reads the slot (#24655). One
    // that may hold a container stays whole: a step of its element
    // (`s[0]++`) does not reach through a captured slot.
    if let Some((slot, bind)) =
        crate::parser::later_vars::split_sigilless(&stmt, |_| true)
    {
        prologue.push(slot);
        rest.push(bind);
        return;
    }
    // A binding declaration (`my $x := …`) arrives wrapped in its bookkeeping
    // statements. Its static half is a plain declaration; the whole binding
    // declaration stays at its position and re-declares the same slot. Without
    // the static half a routine the prologue took was compiled before the name
    // was declared, so it lost its capture of the binding (#11263).
    if let Some(Stmt::VarDecl {
        name,
        type_constraint,
        is_state: false,
        is_our: false,
        is_dynamic,
        ..
    }) = crate::ast::bind_decl::declared(&stmt)
        && !type_constraint
            .as_deref()
            .is_some_and(|tc| tc.starts_with(|c: char| c.is_ascii_lowercase()))
    {
        prologue.push(static_bind_decl(name, type_constraint.clone(), *is_dynamic));
        rest.push(bind_remainder(stmt));
        return;
    }
    let stmt = match stmt {
        Stmt::WillGroup(inner) if crate::ast::var_will::has_begin(&inner) => {
            partition_will_begin(inner, prologue, rest);
            return;
        }
        other => other,
    };
    // A group declaration `my ($a, @b);` splits member by member.
    let mut stmt = stmt;
    if let Some(members) = crate::ast::signature_decl::take_declared_one_by_one(&mut stmt) {
        for member in members {
            partition_stmt(member, prologue, rest);
        }
        return;
    }
    // A destructuring declaration `my ($a, $b) = RHS`: its predeclarations
    // are its static half, the rest assigns at its position.
    if let Some(runtime) = destructure::split(&stmt, prologue) {
        rest.push(runtime);
        return;
    }
    rest.push(stmt);
}

/// The run-time half of the binding declaration `stmt`, whose static half the
/// prologue declared: a bind of that variable (`$x := …`), as rakudo binds at
/// run time the container it declared at compile time. Re-running the whole
/// declaration gave the slot a fresh container, so a routine or class method
/// the prologue had already set up kept the static half's empty one (#22174).
/// A dynamic or sigilless declaration keeps the whole declaration.
// Cost: O(n), n = size of the bound expression (cloned).
fn bind_remainder(stmt: Stmt) -> Stmt {
    let Some(Stmt::VarDecl {
        name,
        expr,
        is_dynamic: false,
        marks,
        ..
    }) = crate::ast::bind_decl::declared(&stmt)
    else {
        return stmt;
    };
    if marks.sigilless_decl || name.starts_with('\\') {
        return stmt;
    }
    Stmt::Assign {
        name: name.clone(),
        expr: expr.clone(),
        op: crate::ast::AssignOp::Bind,
        target_is_sigilless: false,
    }
}

/// The static half of the binding declaration of `name`: the declaration with
/// no initializer, holding what an unbound variable of its sigil holds.
// Cost: O(1).
fn static_bind_decl(name: &str, type_constraint: Option<String>, is_dynamic: bool) -> Stmt {
    let expr = match name.as_bytes().first() {
        Some(b'@') => Expr::Literal(crate::ast::Literal::empty_array()),
        Some(b'%') => Expr::Literal(crate::ast::Literal::from(crate::value::Value::hash(crate::value::ValueMap::default()))),
        _ => Expr::Literal(crate::ast::Literal::NIL),
    };
    Stmt::VarDecl { marks: crate::ast::var_marks::VarMarks {
            static_bind_half: true,
            ..Default::default()
        },
        anonymous: false,
        name: name.to_string(),
        expr,
        type_constraint,
        is_state: false,
        is_our: false,
        is_dynamic,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer: false,
        constant: None,
        bind: None,
        where_constraint: None,
    }
}

/// Whether an enum's value is written out (`3`, `-1`), so that it does not
/// matter when it is computed.
// ast-walkers: allow -- looks through the parentheses and the sign of a literal only
// Cost: O(p), p = parentheses around the literal.
fn is_written_value(value: &Expr) -> bool {
    match value.peel_spelled() {
        Expr::Literal(_) => true,
        Expr::Grouped(inner) | Expr::Unary { expr: inner, .. } => is_written_value(inner),
        _ => false,
    }
}

/// A statement that extends the prologue's bound: a `BEGIN`, a `constant`, and
/// every module load (`use`, `need`, `import`) except a positional pragma
/// (ADR-0134 §2.1.1). A conditional `use` (`use Foo:if(EXPR)`) is one of them;
/// its condition is evaluated in the prologue too.
fn is_begin_time_effect(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Phaser { kind, .. } => *kind == PhaserKind::Begin,
        Stmt::Use { .. } | Stmt::Need { .. } | Stmt::Import { .. } => !is_positional_pragma(stmt),
        Stmt::VarDecl { constant, .. } => constant.is_some(),
        // Rakudo applies an `augment` while it compiles the enclosing code,
        // so code ahead of it already sees what it adds (#20975).
        Stmt::AugmentClass { .. } => true,
        Stmt::WillGroup(inner) => crate::ast::var_will::has_begin(inner),
        // A user `trait_mod:<is>` runs when the declaration is compiled, so its
        // argument sees the unit's lexicals in their static state (#14146).
        // The values of an enum are computed when it is compiled (#25080). A
        // nameless one stays in place: nothing could read its value there.
        Stmt::EnumDecl { custom_traits, .. } => {
            !custom_traits.is_empty() || is_computed_enum(stmt)
        }
        // An `is default(...)` is computed when the class is compiled (#24339).
        Stmt::ClassDecl {
            custom_traits,
            body,
            ..
        } => {
            !custom_traits.is_empty()
                || crate::ast::scope_members(body).any(|member| {
                    is_computed_enum(member) || is_uncomputed_constant(member) || matches!(
                        member,
                        Stmt::HasDecl {
                            type_constraint: Some(_),
                            is_default: Some(value),
                            ..
                        } if !is_written_value(value)
                    )
                })
        }
        Stmt::Package {
            custom_traits, body, ..
        } => {
            !custom_traits.is_empty()
                || crate::ast::scope_members(body)
                    .any(|member| is_computed_enum(member) || is_uncomputed_constant(member))
        }
        // An exported type is its declaration plus a marker.
        crate::ast::sequence!(inner) => inner.iter().any(|stmt| {
            matches!(stmt, Stmt::ClassDecl { body, .. } | Stmt::Package { body, .. }
                if crate::ast::scope_members(body).any(is_uncomputed_constant))
        }),
        Stmt::SubsetDecl { custom_traits, .. } => !custom_traits.is_empty(),
        // A role body's `my constant` is initialised when the role is
        // compiled (#16255), so its initializer sees the unit's lexicals in
        // their static state, like a unit-level `constant`.
        Stmt::RoleDecl {
            custom_traits,
            body,
            ..
        } => {
            !custom_traits.is_empty()
                || crate::ast::scope_members(body).any(|member| {
                    matches!(
                        member,
                        Stmt::VarDecl {
                            constant: Some(_),
                            ..
                        }
                    )
                })
        }
        _ => false,
    }
}

/// Whether `stmt` declares a constant whose value the parse left to the unit: a
/// module's that is loaded from the cache computes it in the prologue again
/// (ADR-21056 A2).
// Cost: O(1).
fn is_uncomputed_constant(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::VarDecl {
            constant: Some(_),
            expr: Expr::PhaserExpr { kind: PhaserKind::Begin, body },
            ..
        } if !matches!(body.last(), Some(Stmt::Expr(Expr::Literal(_) | Expr::Host(_))))
    )
}

/// Whether `stmt` declares an enum by a name, with a value that is no literal.
// Cost: O(v), v = values of the enum.
fn is_computed_enum(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::EnumDecl { name, .. } if !name.as_str().is_empty())
        && has_computed_values(stmt)
}

/// Whether `stmt` declares an enum with a value that is no literal.
// Cost: O(v), v = values of the enum.
fn has_computed_values(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::EnumDecl { variants, .. }
        if variants
            .iter()
            .any(|(_, value)| value.as_ref().is_some_and(|value| !is_written_value(value))))
}

/// The unit's own `trait_mod:<is>` routines and declared types, to tell which
/// lowercase `is NAME` of a class header is a trait. The parser keeps an
/// argument-less `class C is flagged` as a parent name, and the runtime defers
/// a name no type answers to the unit's `trait_mod:<is>` (see
/// `validate_class_parents`); the prologue has to place that declaration the
/// same way a parenthesized `is flagged(...)` one is placed (#14369).
struct DeferredTraitParents {
    has_is_trait_mod: bool,
    /// Whether the unit loads a module (`use`, `need`, `import`): a routine
    /// trait no core handler takes then comes from an import, whose
    /// `trait_mod` the prologue's `use` has in place (#20097).
    loads_modules: bool,
    declared_types: HashSet<String>,
    /// The named parameters of the unit's own `trait_mod:<is>` routines
    /// (`:$marked!`): the trait names a declaration of this unit may use.
    trait_names: HashSet<String>,
}

impl DeferredTraitParents {
    // Cost: O(n), n = top-level statements of the unit.
    fn scan(stmts: &[Stmt]) -> Self {
        let mut has_is_trait_mod = false;
        let mut loads_modules = false;
        let mut declared_types = HashSet::new();
        let mut trait_names = HashSet::new();
        for stmt in crate::ast::scope_members(stmts) {
            match stmt {
                Stmt::Use { .. } | Stmt::Need { .. } | Stmt::Import { .. } => {
                    loads_modules |= !is_positional_pragma(stmt);
                }
                Stmt::SubDecl {
                    name, param_defs, ..
                } => {
                    if name.as_str().starts_with("trait_mod:<is>") {
                        has_is_trait_mod = true;
                        trait_names.extend(
                            param_defs
                                .iter()
                                .filter(|p| p.named)
                                .map(|p| p.name.clone()),
                        );
                    }
                }
                Stmt::ClassDecl { name, .. }
                | Stmt::RoleDecl { name, .. }
                | Stmt::Package { name, .. } => {
                    declared_types.insert(name.resolve().to_string());
                }
                _ => {}
            }
        }
        Self {
            has_is_trait_mod,
            loads_modules,
            declared_types,
            trait_names,
        }
    }

    // Cost: O(p), p = parents of the declaration.
    fn names_trait(&self, stmt: &Stmt) -> bool {
        match stmt {
            // A routine or variable that uses a trait the unit's own
            // `trait_mod:<is>` takes runs it when the declaration is
            // compiled, like a type's (#14146). So does a routine whose trait
            // a module the unit loads exports (#20097).
            Stmt::SubDecl {
                custom_traits,
                param_defs,
                ..
            } => {
                self.uses_unit_trait(custom_traits)
                    || self.uses_imported_trait(custom_traits)
                    || self.params_use_unit_trait(param_defs)
            }
            Stmt::VarDecl { custom_traits, .. }
            | Stmt::TokenDecl { custom_traits, .. }
            | Stmt::RuleDecl { custom_traits, .. } => self.uses_unit_trait(custom_traits),
            Stmt::ClassDecl {
                parents,
                does_parents,
                body,
                ..
            } => {
                (self.has_is_trait_mod
                    && parents.iter().any(|parent| {
                        parent.starts_with(|c: char| c.is_lowercase())
                            && !self.declared_types.contains(parent)
                            && !does_parents.contains(parent)
                    }))
                    || ((self.has_is_trait_mod || self.loads_modules)
                        && self.members_use_user_trait(body))
            }
            Stmt::RoleDecl { body, .. } | Stmt::Package { body, .. } => {
                (self.has_is_trait_mod || self.loads_modules) && self.members_use_user_trait(body)
            }
            _ => false,
        }
    }

    /// Whether a method, attribute or routine declared in a type's body, or a
    /// parameter of one, takes a trait of the unit's own `trait_mod:<is>`: the
    /// trait runs when the type is composed, so the type is a BEGIN-time
    /// effect (#14146).
    // Cost: O(m), m = members of the body.
    fn members_use_user_trait(&self, body: &[Stmt]) -> bool {
        crate::ast::scope_members(body).any(|member| match member {
            Stmt::MethodDecl {
                custom_traits,
                param_defs,
                ..
            }
            | Stmt::SubDecl {
                custom_traits,
                param_defs,
                ..
            } => {
                self.uses_unit_trait(custom_traits)
                    || self.uses_imported_trait(custom_traits)
                    || self.params_use_unit_trait(param_defs)
            }
            Stmt::HasDecl { unknown_traits, .. } => unknown_traits
                .iter()
                .any(|(kind, name, _)| kind == "is" && self.trait_names.contains(name)),
            _ => false,
        })
    }

    // Cost: O(p), p = parameters.
    fn params_use_unit_trait(&self, param_defs: &[crate::ast::ParamDef]) -> bool {
        self.has_is_trait_mod
            && param_defs
                .iter()
                .any(|p| p.traits.iter().any(|t| self.trait_names.contains(t)))
    }

    // Cost: O(t), t = traits of the declaration.
    fn uses_unit_trait(&self, custom_traits: &[(String, Option<Expr>)]) -> bool {
        self.has_is_trait_mod
            && custom_traits
                .iter()
                .any(|(t, _)| self.trait_names.contains(t))
    }

    /// Whether a routine trait comes from a module the unit loads: a trait no
    /// core handler takes, in a unit that loads one (#20097). A name no
    /// handler takes at all is reported unknown, which rakudo does when the
    /// declaration is compiled too.
    // Cost: O(t), t = traits of the declaration.
    fn uses_imported_trait(&self, custom_traits: &[(String, Option<Expr>)]) -> bool {
        self.loads_modules
            && custom_traits
                .iter()
                .any(|(t, _)| !is_core_routine_trait(t))
    }
}

/// A routine trait mutsu handles itself, which leaves the declaration's
/// placement alone: the parser records these beside the user traits (the
/// filter `register_sub_decl` applies before offering the rest to a user
/// `trait_mod:<is>`).
// Cost: O(1).
fn is_core_routine_trait(name: &str) -> bool {
    name.starts_with("__")
        || name.starts_with("DEPRECATED")
        || matches!(
            name,
            "default"
                | "hidden-from-USAGE"
                | "cached"
                | "implementation-detail"
                | "test-assertion"
        )
}

/// A lexical pragma that mutsu applies as run-time state at the statement's
/// own position (`use strict`, `no strict`, `use fatal`, `use soft`, ...). It
/// stays where it is: moving it into the prologue would switch the mode on for
/// the run-time statements that precede it. Only the pragmas of
/// [`is_known_pragma_name`] count, so `use lib` (which extends the search path
/// the prologue's loads resolve against) and `use if` (which enables the `:if`
/// adverb of a later conditional `use`) stay BEGIN-time effects, as does a
/// lowercase-named real module such as `vars`.
fn is_positional_pragma(stmt: &Stmt) -> bool {
    let module = match stmt {
        Stmt::Use { module, .. } | Stmt::No { module, .. } | Stmt::Need { module } => module,
        _ => return false,
    };
    is_known_pragma_name(module)
}

pub(crate) use crate::compile_shared::is_known_pragma_name;

/// Split a `will begin` group: the declaration's static half and each `begin`
/// phaser go to the prologue, in source order, with `$_` bound to the declared
/// container. The initializer and the other trait phasers stay at run time.
// ast-walkers: allow -- a transform: moves statements into the prologue
fn partition_will_begin(inner: Vec<Stmt>, prologue: &mut Vec<Stmt>, rest: &mut Vec<Stmt>) {
    let mut members = inner.into_iter();
    let Some(decl) = members.next() else {
        return;
    };
    let name = match &decl {
        Stmt::VarDecl { name, .. } => name.clone(),
        _ => {
            rest.push(decl);
            rest.extend(members);
            return;
        }
    };
    partition_stmt(decl, prologue, rest);
    let mut later = Vec::new();
    for member in members {
        match member {
            Stmt::Phaser { spans: _,
                kind: PhaserKind::Begin,
                mut body,
                condition,
                end_index,
                bare,
                scope,
            } => {
                if let [Stmt::Given { topic, .. }] = body.as_mut_slice() {
                    *topic = Expr::Var(name.clone());
                }
                prologue.push(Stmt::Phaser { spans: Default::default(),
                    kind: PhaserKind::Begin,
                    body,
                    condition,
                    end_index,
                    bare,
                    scope,
                });
            }
            other => later.push(other),
        }
    }
    rest.extend(later);
}

/// A statement whose whole effect happens at BEGIN time in Rakudo: the `BEGIN`
/// phaser itself, a module load, and every declarator a BEGIN can observe.
// ast-walkers: allow -- classifies one statement, looking through its grouping only
fn is_begin_time_stmt(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Phaser { kind, .. } => *kind == PhaserKind::Begin,
        Stmt::VarDecl { constant, .. } => constant.is_some(),
        // A `unit module Foo;` is a body-less marker that puts every following
        // top-level statement into `Foo`; it has to precede them in the prologue
        // just as it does in the source.
        Stmt::Package { .. }
        | Stmt::Use { .. }
        | Stmt::No { .. }
        | Stmt::Need { .. }
        | Stmt::Import { .. }
        | Stmt::SubDecl { .. }
        | Stmt::ProtoDecl { .. }
        | Stmt::TokenDecl { .. }
        | Stmt::RuleDecl { .. }
        | Stmt::ProtoToken { .. }
        | Stmt::ClassDecl { .. }
        | Stmt::RoleDecl { .. }
        | Stmt::EnumDecl { .. }
        | Stmt::SubsetDecl { .. }
        | Stmt::AugmentClass { .. } => true,
        // A package-like declaration with a header (`class C is export { }`,
        // `class C:ver<1> { }`) is the declaration wrapped in its meta setters
        // and export registration, so a BEGIN block sees the class just as it
        // does a bare one.
        Stmt::PackageHeaderGroup(_) => {
            crate::ast::package_header::declaration(stmt).is_some_and(is_begin_time_stmt)
        }
        _ => false,
    }
}

impl crate::runtime::Interpreter {
    /// Run only a unit's BEGIN prologue. Used when a post-parse check rejects
    /// the unit: in Rakudo the BEGIN-time effects already ran while the unit
    /// was being parsed, before that check could report (ADR-0134 §2.1.5).
    pub(crate) fn run_begin_prologue_only(
        &mut self,
        prologue: &[Stmt],
    ) -> Result<(), crate::value::RuntimeError> {
        let mut compiler = crate::compiler::Compiler::new();
        compiler.set_current_package(self.current_package());
        compiler.is_mainline = true;
        let (code, compiled_fns) = compiler.compile(prologue);
        self.run_top(&code, &compiled_fns).map(|_| ())
    }
}
