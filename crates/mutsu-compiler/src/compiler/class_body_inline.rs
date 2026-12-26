//! A `my class` body's per-entry part, lowered into the declaring routine
//! (ADR-17639 D2).
//!
//! A class declared in a routine registers once per site; its body's
//! statements (`my $y = $x * 10`) run on every entry of the routine. Run as
//! class-body chunks, they make the declaration non-static: every entry runs
//! `run_class_body`, persists the body's lexicals into `package_lexicals` and
//! injects them back into every method call.
//!
//! For a body whose per-entry part is simple (untyped scalar `my`s and plain
//! statements), the compiler instead declares the body's `my`s as slots of the
//! declaring routine before the class registers, so the method bodies read
//! them as outer lexicals that the capture pass boxes and captures (D1's
//! cell), and compiles the statements right after the `RegisterDecl` op. The
//! registered body is then purely declarative, and a re-entry takes the
//! static path.
//!
//! Write order (ADR-17639 D2): the capture is written where `RegisterDecl`
//! runs, then the statements run. Neither happens at routine entry.

use super::*;

/// A class body split for D2: the declarative part the class registers, and
/// the per-entry statements the routine runs after the registration.
pub(super) struct InlineClassBody {
    /// The `ClassDecl` with the per-entry statements removed.
    pub(super) decl: Stmt,
    /// The per-entry statements, in source order.
    pub(super) per_entry: Vec<Stmt>,
}

impl InlineClassBody {
    /// The variables of the body that become slots of the routine.
    // Cost: O(p), p = per-entry statements.
    pub(super) fn lexicals(&self) -> Vec<Symbol> {
        let names = self.per_entry.iter().filter_map(plain_scalar_decl);
        names.map(Symbol::intern).collect()
    }
}

/// Whether `stmt` is a declaration the class registration handles alone.
fn is_declarative(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::SetLine(..) | Stmt::HasDecl { .. } | Stmt::MethodDecl { .. } => true,
        Stmt::DoesDecl { args, .. } => args.is_none(),
        _ => false,
    }
}

/// The scalar a D2-eligible body `my` declares, or `None` when the
/// declaration needs the class-body path (a type, a trait, a bind, `our`,
/// `state`, a dynamic or non-scalar variable, a constant).
fn plain_scalar_decl(stmt: &Stmt) -> Option<&str> {
    let Stmt::VarDecl {
        name,
        anonymous: false,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        custom_traits,
        constant: None,
        bind: None,
        where_constraint: None,
        ..
    } = stmt
    else {
        return None;
    };
    // A scalar's name carries no sigil (`my $y` is `y`); a twigil, a
    // package-qualified name or another sigil keeps the class-body path.
    (custom_traits.is_empty()
        && name
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_')
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\''))
    .then_some(name.as_str())
}

/// Whether `stmt` is a per-entry statement D2 can run in the routine.
fn is_inline_statement(stmt: &Stmt) -> bool {
    match stmt {
        Stmt::Expr(expr) => !matches!(expr, Expr::DoBlock { .. }),
        Stmt::Say(..) | Stmt::Put(..) | Stmt::Print(..) | Stmt::Note(..) | Stmt::Call { .. } => {
            true
        }
        Stmt::Assign {
            target_is_sigilless: false,
            ..
        } => true,
        _ => plain_scalar_decl(stmt).is_some(),
    }
}

impl Compiler {
    /// Split a routine's `my class` for D2, or `None` when its body keeps the
    /// class-body path: it has no per-entry statement, one D2 cannot run in
    /// the routine, or a `my` whose name the routine already binds.
    // Cost: O(b), b = body statements.
    pub(super) fn split_inline_class_body(&self, decl: &Stmt) -> Option<InlineClassBody> {
        let Stmt::ClassDecl {
            body,
            is_lexical: true,
            name_expr: None,
            ..
        } = decl
        else {
            return None;
        };
        if !self.is_routine || Self::is_stub_class_body(body) {
            return None;
        }
        let mut per_entry = Vec::new();
        let mut kept = Vec::with_capacity(body.len());
        let mut names: Vec<&str> = Vec::new();
        for stmt in body {
            if is_declarative(stmt) {
                kept.push(stmt.clone());
                continue;
            }
            if !is_inline_statement(stmt) {
                return None;
            }
            if let Some(name) = plain_scalar_decl(stmt) {
                // The body's `my` becomes a slot of the routine, so the name
                // must be free there: not a local, not an outer lexical the
                // routine could read, and declared once in the body.
                if self.local_map.contains_key(name)
                    || self.enclosing_local_names.contains(name)
                    || names.contains(&name)
                {
                    return None;
                }
                names.push(name);
            }
            per_entry.push(stmt.clone());
        }
        if per_entry.is_empty() {
            return None;
        }
        let mut decl = decl.clone();
        if let Stmt::ClassDecl { body, .. } = &mut decl {
            *body = kept;
        }
        Some(InlineClassBody { decl, per_entry })
    }

    /// Declare the per-entry `my`s as slots of the routine, before the class
    /// registers, so the method bodies compile them as outer lexicals.
    // Cost: O(p), p = per-entry statements.
    pub(super) fn declare_inline_class_body_lexicals(&mut self, per_entry: &[Stmt]) {
        // They are the class body's variables: a `my` of the same name in the
        // routine is another one.
        let routine_vars = self.assigned_my_vars.clone();
        for stmt in per_entry {
            if plain_scalar_decl(stmt).is_none() {
                continue;
            }
            let mut decl = stmt.clone();
            if let Stmt::VarDecl {
                expr,
                has_initializer,
                ..
            } = &mut decl
            {
                *expr = Expr::Literal(crate::ast::Literal::NIL);
                *has_initializer = false;
            }
            self.compile_stmt(&decl);
        }
        self.assigned_my_vars = routine_vars;
    }

    /// Run the per-entry statements after `RegisterDecl`, with the class as
    /// their `$?CLASS` and `$?PACKAGE`. A body `my` with an initializer is an assignment to
    /// the slot declared before the registration: a second declaration would
    /// give the slot a fresh container, which the methods' capture would not
    /// see.
    // Cost: O(p), p = per-entry statements.
    pub(super) fn compile_inline_class_body(&mut self, decl: &Stmt, per_entry: &[Stmt]) {
        let Stmt::ClassDecl {
            name,
            is_hidden,
            decl_id,
            ..
        } = decl
        else {
            return;
        };
        let storage = self.declared_class_storage_name(
            name.as_str(),
            self.decl_name_is_prequalified(),
            true,
            *decl_id,
        );
        // The statements run in the class, as a class-body chunk does: their
        // `$?PACKAGE` and `$?CLASS` name it.
        let saved_package = self.enclosing_package.replace(storage.clone());
        let saved_class = self.static_class.replace(storage);
        let saved_hidden = std::mem::replace(&mut self.static_class_hidden, *is_hidden);
        for stmt in per_entry {
            match stmt {
                Stmt::VarDecl {
                    name,
                    expr,
                    has_initializer: true,
                    ..
                } => self.compile_stmt(&Stmt::Assign {
                    name: name.clone(),
                    expr: expr.clone(),
                    op: crate::ast::AssignOp::Assign,
                    target_is_sigilless: false,
                }),
                Stmt::VarDecl { .. } => {}
                _ => self.compile_stmt(stmt),
            }
        }
        self.static_class = saved_class;
        self.enclosing_package = saved_package;
        self.static_class_hidden = saved_hidden;
    }
}
