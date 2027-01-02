//! The variables a `use` in a type's or package's body imports.
//!
//! Rakudo installs an imported `$x` in the lexical pad of the body that holds
//! the `use`: the body's methods and subs read the module's variable, whatever
//! the program around the type declares under the name. The methods of a body
//! are compiled from its statements, each on its own, so the import has to
//! stand among them: this pass puts `my $x := <the module's $x>` behind the
//! `use`, for each variable the parse-time scan of the module lists
//! (`parser::scanned_exported_vars`). `VarMarks::imported_from` says where the
//! binding's value comes from.
//!
//! A `use` in a plain block is the compiler's own (`Compiler::bind_block_imported_vars`),
//! and so are the types a module exports. A `sub EXPORT` hook's values are known
//! to the import alone.

use crate::ast::{Expr, Stmt};
use crate::ast_visit::{VisitMut, walk_stmt_mut};
use crate::parser::ExportedVar;

/// Declare what the `use`s of each type and package body in `stmts` import.
// Cost: O(n + v), n = size of the unit, v = the exported variables of the
// modules its bodies use.
pub(super) fn declare(stmts: &mut Vec<Stmt>) {
    BodyImports.visit_stmts_mut(stmts);
}

struct BodyImports;

impl VisitMut for BodyImports {
    fn visit_stmt_mut(&mut self, stmt: &mut Stmt) {
        if let Stmt::ClassDecl {
            body,
            is_unit: false,
            ..
        }
        | Stmt::Package {
            body,
            is_unit: false,
            ..
        }
        | Stmt::RoleDecl { body, .. }
        | Stmt::AugmentClass { body, .. } = stmt
        {
            declare_in(body);
        }
        walk_stmt_mut(self, stmt);
    }
}

/// Put the declarations behind each `use` of the package body `body`.
// Cost: O(b + v), b = the body's statements, v = the exported variables.
fn declare_in(body: &mut Vec<Stmt>) {
    let mut declared = std::collections::HashSet::new();
    let mut at = 0;
    while at < body.len() {
        let imports = imports_of(&body[at], &mut declared);
        at += 1;
        let count = imports.len();
        body.splice(at..at, imports);
        at += count;
    }
}

/// The declarations of the variables that `stmt` imports when it is a `use`,
/// less the names in `declared`, to which they are added.
// Cost: O(v), v = the module's exported variables.
fn imports_of(stmt: &Stmt, declared: &mut std::collections::HashSet<String>) -> Vec<Stmt> {
    let Stmt::Use {
        module,
        tags,
        condition: None,
        arg: None,
        ..
    } = stmt
    else {
        return Vec::new();
    };
    let Some(vars) = crate::parser::scanned_exported_vars(module) else {
        return Vec::new();
    };
    vars.iter()
        .filter(|var| var.imported_by(tags))
        .filter_map(|var| {
            let decl = variable_binding(var, Some(module))?;
            declared.insert(var.export_key()).then_some(decl)
        })
        .collect()
}

/// `my <name> := <sigil><package>::<name>` for the exported variable `var`
/// (`my \\NAME := ...` for a sigil-less constant), expanded as the parser expands a binding declaration, or `None` for a name
/// with a twigil, which names no plain package variable. The right-hand side
/// only selects the bind shape. `from` is the module the value comes from,
/// when the compiler has no other word of it.
// Cost: O(n), n = length of the qualified name.
pub fn variable_binding(var: &ExportedVar, from: Option<&str>) -> Option<Stmt> {
    let (sigil, bare) = match var.name.chars().next()? {
        sigil @ ('@' | '%') => (Some(sigil), &var.name[1..]),
        _ => (None, var.name.as_str()),
    };
    if !bare.starts_with(|c: char| c.is_alphabetic() || c == '_') {
        return None;
    }
    let qualified = format!("{}::{bare}", var.package);
    let imported_from = from.map(Into::into);
    let imported_by_hook = var.hook && from.is_some();
    if var.term {
        let marks = crate::ast::var_marks::VarMarks {
            sigilless_decl: true,
            bound: true,
            term: crate::ast::var_marks::TermMark::Bound,
            imported_from,
            imported_by_hook,
            ..Default::default()
        };
        let expr = Expr::BareWord(qualified);
        let decl = binding(marks, var.name.clone(), expr, true, None);
        return Some(crate::ast::var_marks::bind_group(vec![decl]));
    }
    let (expr, bind) = match sigil {
        Some('@') => (Expr::ArrayVar(qualified), None),
        Some(_) => (Expr::HashVar(qualified), None),
        None => (
            Expr::Var(qualified),
            Some(crate::ast::bind_decl::BindKind::Scalar),
        ),
    };
    let marks = crate::ast::var_marks::VarMarks {
        imported_from,
        imported_by_hook,
        ..Default::default()
    };
    Some(crate::ast::bind_decl::expand(binding(
        marks,
        var.name.clone(),
        expr,
        false,
        bind,
    )))
}

/// `my <name> := <expr>` as the parser leaves it.
// Cost: O(1).
fn binding(
    marks: crate::ast::var_marks::VarMarks,
    name: String,
    expr: Expr,
    has_initializer: bool,
    bind: Option<crate::ast::bind_decl::BindKind>,
) -> Stmt {
    Stmt::VarDecl {
        marks,
        anonymous: false,
        name,
        expr,
        type_constraint: None,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer,
        constant: None,
        bind,
        where_constraint: None,
    }
}
