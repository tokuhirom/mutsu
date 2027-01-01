//! Splitting a package body the BEGIN prologue moves ahead (ADR-0134 §7,
//! slice 1 residue, #10332).
//!
//! Rakudo composes a `class` (or a `module`/`package`) at BEGIN time, but it
//! runs the bare statements of the body at run time, in the body's source
//! position:
//!
//! ```raku
//! say 1; class B { say 2 }; BEGIN say 3    # 3 1 2
//! ```
//!
//! So a declaration the prologue takes is split in two. The prologue keeps
//! the declaration with its BEGIN-time part: every declarator (attributes,
//! methods, subs, nested types, `use`, phasers) and the static half of each
//! variable declaration. The run-time part (the bare statements, and the
//! initializers as assignments) stays at the declaration's position as a
//! [`Stmt::PackageRuntimeBody`], which re-enters the package to run them.
//! The two parts share the body's lexicals through the package's static
//! store, the way the body's methods already do.

use crate::ast::{Expr, PackageRuntimeDecl, PhaserKind, Stmt};
use crate::ast_visit::Visit;

/// Split top-level package declarations in place, preserving their source
/// order and leaving each run-time body immediately after its declaration.
pub(super) fn split_unit_bodies(stmts: &mut Vec<Stmt>) {
    let mut split = Vec::with_capacity(stmts.len());
    for stmt in std::mem::take(stmts) {
        let can_split = match &stmt {
            // A value-form `BEGIN` of the body runs with the declaration, which
            // the prologue pass arranges on the whole body.
            Stmt::ClassDecl { body, .. } => !body.iter().any(|member| {
                super::nested::has_begin_value(member) || matches!(
                    member,
                    Stmt::VarDecl { .. }
                        | Stmt::ClassDecl { .. }
                        | Stmt::Package { .. }
                        | crate::ast::sequence!(_)
                )
            }),
            _ => false,
        };
        let (declaration, runtime) = if can_split {
            split_package_decl(stmt)
        } else {
            (stmt, None)
        };
        split.push(declaration);
        split.extend(runtime);
    }
    *stmts = split;
}

/// Split a declaration the prologue takes into its BEGIN-time declaration and
/// its run-time part. A declaration with no run-time part comes back
/// unchanged, with `None`.
// ast-walkers: allow -- a transform: splits the top-level members of a package body
pub(super) fn split_package_decl(stmt: Stmt) -> (Stmt, Option<Stmt>) {
    match stmt {
        Stmt::ClassDecl {
            name_expr: None,
            ..
        }
        | Stmt::Package { .. } => {
            let mut stmt = stmt;
            let (name, body, decl) = match &mut stmt {
                Stmt::ClassDecl {
                    name,
                    body,
                    is_lexical,
                    decl_id,
                    ..
                } => {
                    let decl = PackageRuntimeDecl::Class {
                        is_lexical: *is_lexical,
                        decl_id: *decl_id,
                    };
                    (*name, body, decl)
                }
                Stmt::Package { name, body, .. } => (*name, body, PackageRuntimeDecl::Package),
                _ => unreachable!(),
            };
            if !splittable_body(body) {
                return (stmt, None);
            }
            let runtime = match split_body(std::mem::take(body)) {
                Ok((decls, runtime)) => {
                    *body = decls;
                    if matches!(decl, PackageRuntimeDecl::Class { .. }) {
                        declare_attributes_of(&runtime, body);
                    }
                    runtime
                }
                Err(unchanged) => {
                    *body = unchanged;
                    return (stmt, None);
                }
            };
            let mut lexicals: Vec<String> =
                crate::compiler::Compiler::package_body_runtime_lexical_names(body)
                    .into_iter()
                    .collect();
            lexicals.sort();
            let mut our_names: Vec<String> =
                crate::compiler::Compiler::package_body_our_names(body)
                    .into_iter()
                    .collect();
            our_names.sort();
            let constants = crate::compiler::Compiler::package_body_our_constants(body);
            let routines = crate::compiler::Compiler::import_hiding_routines(body).collect();
            let runtime = Stmt::PackageRuntimeBody {
                name,
                body: runtime,
                lexicals,
                our_names,
                constants,
                routines,
                decl,
            };
            (stmt, Some(runtime))
        }
        // An exported type (`class C is export { }`) is the declaration plus
        // its `__MUTSU_EXPORT_TYPE__` marker.
        mut stmt @ crate::ast::sequence!(_) => {
            let mut runtime = Vec::new();
            for member in stmt.sequence_mut().expect("a statement sequence") {
                let taken = std::mem::replace(member, Stmt::SyntheticBlock(Vec::new()));
                let (taken, member_runtime) = split_package_decl(taken);
                *member = taken;
                runtime.extend(member_runtime);
            }
            let runtime = match runtime.len() {
                0 => None,
                1 => runtime.pop(),
                _ => Some(Stmt::SyntheticBlock(runtime)),
            };
            (stmt, runtime)
        }
        other => (other, None),
    }
}

/// A `has` in a block of a class body declares its attribute with the class,
/// whether the block runs or not: give the declaration `body` those of the
/// run-time part. The block's own statement then finds it declared, and hands
/// it a default that reads what the block declares
/// (`Interpreter::bind_nested_attribute_default`): the declaration leaves that
/// one out, as the class body does not have those names.
// Cost: O(n), n = size of `runtime`.
fn declare_attributes_of(runtime: &[Stmt], body: &mut Vec<Stmt>) {
    let mut nested = Vec::new();
    crate::opcode::collect_nested_has_decl_stmts(runtime, &mut nested);
    if nested.is_empty() {
        return;
    }
    let mut names = Names::default();
    for stmt in runtime {
        names.visit_stmt(stmt);
    }
    let declared = names.declared;
    body.extend(nested.into_iter().map(|stmt| {
        let mut stmt = stmt.clone();
        if let Stmt::HasDecl { default, .. } = &mut stmt
            && let Some(expr) = default
        {
            let mut used = Names::default();
            used.visit_expr(expr);
            if used.used.iter().any(|name| declared.contains(name)) {
                *default = None;
            }
        }
        stmt
    }));
}

/// The names some code declares and uses.
#[derive(Default)]
struct Names {
    declared: std::collections::HashSet<String>,
    used: std::collections::HashSet<String>,
}

impl<'ast> crate::ast_visit::Visit<'ast> for Names {
    fn visit_name(&mut self, name: &str, kind: crate::ast_visit::NameKind) {
        let names = if super::nested_exports::is_declaration(kind) {
            &mut self.declared
        } else {
            &mut self.used
        };
        names.insert(name.trim_start_matches(['$', '@', '%', '&', '\\']).to_string());
    }
}

/// A stub body (`class A { ... }`) is a declaration only.
fn splittable_body(body: &[Stmt]) -> bool {
    !crate::ast::stub::is_stub_package_body(body)
        && !body.iter().filter(|s| !s.is_marker()).all(
            |s| matches!(s, Stmt::Expr(Expr::Call { name, .. }) if is_internal_call(name.as_str())),
        )
}

/// Split a body into its BEGIN-time statements and its run-time ones. When
/// nothing in it runs at run time, the body comes back untouched as `Err`.
fn split_body(body: Vec<Stmt>) -> Result<(Vec<Stmt>, Vec<Stmt>), Vec<Stmt>> {
    if !body.iter().any(has_runtime_part) {
        return Err(body);
    }
    let mut decls = Vec::with_capacity(body.len());
    let mut runtime = Vec::new();
    for stmt in body {
        split_body_stmt(stmt, &mut decls, &mut runtime);
    }
    // The run-time part compiles its statements in the package scope without
    // a block of its own, so the body's block phasers need one to queue in:
    // `ENTER` before the statements, `LEAVE` after them.
    if runtime.iter().any(is_block_phaser) {
        runtime = vec![block_of(runtime)];
    }
    Ok((decls, runtime))
}

// ast-walkers: allow -- a transform: splits the top-level members of a package body
fn split_body_stmt(stmt: Stmt, decls: &mut Vec<Stmt>, runtime: &mut Vec<Stmt>) {
    match stmt {
        // The line marker goes to both halves, so each statement keeps its line.
        Stmt::SetLine(..) => {
            runtime.push(stmt.clone());
            decls.push(stmt);
        }
        Stmt::VarDecl { .. } if splittable_var_decl(&stmt) => {
            match crate::runtime::phasers::split_var_decl(&stmt) {
                Some((static_decl, assign)) => {
                    decls.push(static_decl);
                    runtime.extend(assign);
                }
                None => decls.push(stmt),
            }
        }
        Stmt::ClassDecl { .. } | Stmt::Package { .. } | crate::ast::sequence!(_) => {
            // A group declaration `my ($a, @b);` splits member by member.
            let mut stmt = stmt;
            if let Some(members) = crate::ast::signature_decl::take_declared_one_by_one(&mut stmt) {
                for member in members {
                    split_body_stmt(member, decls, runtime);
                }
                return;
            }
            let (decl, decl_runtime) = split_package_decl(stmt);
            decls.push(decl);
            runtime.extend(decl_runtime);
        }
        mut stmt if is_runtime_stmt(&stmt) => {
            decls.extend(take_enum_operand(&mut stmt));
            decls.extend(methods_in_expressions(&stmt));
            runtime.push(stmt);
        }
        _ => decls.push(stmt),
    }
}

/// Whether `stmt` contributes anything to a body's run-time part.
// ast-walkers: allow -- looks at the top-level members of a package body only
fn has_runtime_part(stmt: &Stmt) -> bool {
    match stmt {
        stmt if stmt.is_routine_traits() => false,
        Stmt::VarDecl {
            bind,
            has_initializer,
            ..
        } => {
            splittable_var_decl(stmt)
                && (*has_initializer || *bind == Some(crate::ast::bind_decl::BindKind::Scalar))
        }
        Stmt::ClassDecl { .. } | Stmt::Package { .. } => {
            matches!(split_package_decl(stmt.clone()), (_, Some(_)))
        }
        // Mirrors `split_body_stmt`: a group declaration splits member by
        // member, and any other block only splits the types it declares.
        stmt if let Some(members) = crate::ast::signature_decl::declared_one_by_one(stmt) => {
            members.iter().any(has_runtime_part)
        }
        crate::ast::sequence!(inner) => inner.iter().any(|s| {
            matches!(s, Stmt::ClassDecl { .. } | Stmt::Package { .. }) && has_runtime_part(s)
        }),
        _ => is_runtime_stmt(stmt),
    }
}

/// A plain `my`/`our` variable whose initializer runs at run time. A
/// `state`, dynamic or exported variable, and a code variable (which a
/// method may call as a class-scoped routine), keep their declaration whole.
fn splittable_var_decl(stmt: &Stmt) -> bool {
    let Stmt::VarDecl {
        name,
        is_state,
        is_dynamic,
        is_export,
        constant,
        ..
    } = stmt
    else {
        return false;
    };
    !is_state
        && !is_dynamic
        && !is_export
        && !name.starts_with('&')
        && !constant.is_some()
}

/// A statement that runs at run time in Rakudo and declares nothing.
fn is_runtime_stmt(stmt: &Stmt) -> bool {
    match stmt {
        // The variable-trait applications and phaser replays a body's `my $x
        // is foo` hoists (ADR-12131) run with the body, not when it composes.
        _ if is_var_trait_stmt(stmt) => true,
        // A body's own block phasers run with the body.
        _ if is_block_phaser(stmt) => true,
        // A body's `CATCH`/`CONTROL` handles the statements that run with
        // the body (#22352).
        Stmt::Catch(_) | Stmt::Control(_) => true,
        // An anonymous method (`method { $!x }`) is validated against the
        // class's attributes while the class composes.
        Stmt::Expr(Expr::AnonSubParams { params, .. }) => {
            params.first().map(String::as_str) != Some("self")
        }
        Stmt::Expr(Expr::Call { name, .. }) => !is_internal_call(name.as_str()),
        Stmt::Expr(_)
        | Stmt::Say(_)
        | Stmt::Put(_)
        | Stmt::Print(_)
        | Stmt::Note(_)
        | Stmt::Call { .. }
        | Stmt::Assign { .. }
        | Stmt::For { .. }
        | Stmt::If { .. }
        | Stmt::While { .. }
        | Stmt::Loop { .. }
        | Stmt::Given { .. }
        | Stmt::Block(_)
        | Stmt::Die(_)
        | Stmt::Fail(_) => true,
        _ => false,
    }
}

/// Takes the enum out of `enum E <a b> does R`. A `does` behind the values is
/// the operator, applied to the Map a declaration of an enum gives: the enum is
/// declared with the package, the role is mixed into a Map at run time.
// Cost: O(k), k = roles applied.
fn take_enum_operand(stmt: &mut Stmt) -> Option<Stmt> {
    let Stmt::Expr(expr) = stmt else {
        return None;
    };
    let mut operand = expr;
    while let Expr::Binary { left, op, .. } = operand {
        if !matches!(op, crate::token_kind::TokenKind::Ident(word) if word == "does") {
            return None;
        }
        operand = left;
    }
    match operand {
        Expr::DoStmt(inner) if matches!(**inner, Stmt::EnumDecl { .. }) => {
            let taken = std::mem::replace(operand, Expr::Hash(Vec::new(), crate::ast::HashSpelling::Composer));
            match taken {
                Expr::DoStmt(declaration) => Some(*declaration),
                _ => None,
            }
        }
        _ => None,
    }
}

/// The methods `stmt` declares inside its expressions (`say (method m { 5 })`):
/// a `method` joins the class wherever it stands, and the class composes
/// before the statement runs. The statement keeps the method as its value.
// Cost: O(n), n = size of `stmt`; the copies are O(their size).
fn methods_in_expressions(stmt: &Stmt) -> Vec<Stmt> {
    use crate::ast_visit::Visit;
    struct Methods(Vec<Stmt>);
    impl<'a> Visit<'a> for Methods {
        fn visit_stmt(&mut self, stmt: &'a Stmt) {
            // A nested type has methods of its own.
            if !matches!(
                stmt,
                Stmt::ClassDecl { .. }
                    | Stmt::RoleDecl { .. }
                    | Stmt::Package { .. }
                    | Stmt::AugmentClass { .. }
            ) {
                crate::ast_visit::walk_stmt(self, stmt);
            }
        }
        fn visit_expr(&mut self, expr: &'a Expr) {
            if let Expr::DoStmt(inner) = expr
                && matches!(
                    **inner,
                    Stmt::MethodDecl {
                        is_my: false,
                        is_our: false,
                        ..
                    }
                )
            {
                self.0.push((**inner).clone());
            }
            crate::ast_visit::walk_expr(self, expr);
        }
    }
    let mut methods = Methods(Vec::new());
    methods.visit_stmt(stmt);
    methods.0
}

/// The statements `body` as one block statement.
fn block_of(body: Vec<Stmt>) -> Stmt {
    Stmt::Block(body)
}

/// A phaser of the queues a block runs around its statements.
fn is_block_phaser(stmt: &Stmt) -> bool {
    let Stmt::Phaser { kind, .. } = stmt else {
        return false;
    };
    [
        PhaserKind::Enter,
        PhaserKind::Leave,
        PhaserKind::Keep,
        PhaserKind::Undo,
        PhaserKind::Pre,
        PhaserKind::Post,
    ]
    .contains(kind)
}

/// A variable-trait application or replay
/// ([`super::nested::var_traits::lift_package_var_traits`]).
fn is_var_trait_stmt(stmt: &Stmt) -> bool {
    matches!(stmt, Stmt::VarTrait { .. })
}

/// A call the parser synthesizes as a marker (`__MUTSU_EXPORT_TYPE__`, ...),
/// which is part of a declaration. A `...` is not: in a body that is no stub
/// it runs where it stands.
fn is_internal_call(name: &str) -> bool {
    (name.starts_with("__mutsu") || name.starts_with("__MUTSU"))
        && !crate::ast::stub::is_marker(name)
}
