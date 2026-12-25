//! The plain names of a block's placeholder parameters: `{ @^a; @a.elems }` is
//! `-> @a { @a.elems }`, so `@a` names the parameter in the rest of the block
//! and in every block below (#24085).
//!
//! The parameter is stored under its placeholder spelling (`@^a`, `:n`), so a
//! body that uses the plain name gets `my @a := @^a;` ahead of it. A nested
//! block then captures `@a` as it does any variable. `$^a` needs none: the
//! compiler and the VM read a free `$a` as `$^a`.

use super::bind_decl::{self, BindKind};
use super::prefix_phaser_decls::{mentions, var_decl};
use super::var_marks::VarMarks;
use super::{Expr, Stmt};

/// Bind in `body` the plain name of each of its placeholder parameters
/// `params` that the body uses.
// Cost: O(p * n), p = placeholders other than `$^a`, n = size of `body`.
pub(crate) fn bind_plain_names<S: AsRef<str>>(params: &[S], body: &mut Vec<Stmt>) {
    let binds: Vec<Stmt> = params
        .iter()
        .filter_map(|param| {
            let param = param.as_ref();
            let (sigil, spelled) = match param.strip_prefix(['@', '%', '&']) {
                Some(rest) => (&param[..1], rest),
                None if param.starts_with(':') => ("", param),
                None => return None,
            };
            let plain = format!("{sigil}{}", spelled.strip_prefix(['^', ':'])?);
            let used = body.iter().any(|stmt| mentions(stmt, &plain))
                || body.iter().any(|stmt| mentions(stmt, "&EVAL"));
            (used && !super::has_var_decl(body, &plain)).then(|| bind(plain, sigil, spelled))
        })
        .collect();
    body.splice(0..0, binds);
}

/// Whether `stmt` is a declaration [`bind_plain_names`] put into a block.
// Cost: O(|name|).
pub fn is_plain_name_bind(stmt: &Stmt) -> bool {
    let decl = match stmt {
        crate::ast::sequence!(stmts) => stmts.first(),
        stmt => Some(stmt),
    };
    let Some(Stmt::VarDecl {
        name, expr, marks, ..
    }) = decl
    else {
        return false;
    };
    let (sigil, spelled) = match expr {
        Expr::ArrayVar(spelled) => ("@", spelled),
        Expr::HashVar(spelled) => ("%", spelled),
        Expr::CodeVar(spelled) => ("&", spelled),
        Expr::Var(spelled) => ("", spelled),
        _ => return false,
    };
    !marks.declared_at.is_some()
        && spelled
            .strip_prefix(['^', ':'])
            .is_some_and(|plain| name.strip_prefix(sigil) == Some(plain))
}

/// `my PLAIN := PLACEHOLDER`.
// Cost: O(n), n = length of the names.
fn bind(plain: String, sigil: &str, spelled: &str) -> Stmt {
    let spelled = spelled.to_string();
    let placeholder = match sigil {
        "@" => Expr::ArrayVar(spelled),
        "%" => Expr::HashVar(spelled),
        "&" => Expr::CodeVar(spelled),
        _ => Expr::Var(spelled),
    };
    let marks = VarMarks {
        bound: sigil != "&",
        ..Default::default()
    };
    let bind = sigil.is_empty().then_some(BindKind::Scalar);
    bind_decl::expand(var_decl(plain, placeholder, marks, bind))
}

/// The statement of `body` that declares `plain`, the plain name of the
/// placeholder `param`, other than the one [`bind_plain_names`] adds.
// Cost: O(n), n = statements of `body`'s own scope.
pub fn plain_name_declaration(body: &[Stmt], param: &str, plain: &str) -> Option<usize> {
    let spelled = param.trim_start_matches(['@', '%', '&']);
    // `$^a` gets no declaration of its own.
    let bound = !param.starts_with('^');
    let is_added = |stmt: &Stmt| {
        let decl = match stmt {
            super::sequence!(group) => group.first(),
            _ => Some(stmt),
        };
        matches!(
            decl,
            Some(Stmt::VarDecl {
                expr: Expr::ArrayVar(source)
                    | Expr::HashVar(source)
                    | Expr::CodeVar(source)
                    | Expr::Var(source),
                ..
            }) if source == spelled
        )
    };
    body.iter().position(|stmt| {
        super::has_var_decl(std::slice::from_ref(stmt), plain) && !(bound && is_added(stmt))
    })
}

/// [`bind_plain_names`] for the block or routine `expr` is.
// Cost: O(p * n), n = size of the body, p = its placeholders.
pub(super) fn bind_in_expr(expr: &mut Expr) {
    match expr {
        Expr::AnonSubParams { params, body, .. } => bind_plain_names(params, body),
        // A block called on the spot gets its signature from its body later.
        Expr::AnonSub { body, .. } => {
            let params = super::collect_placeholders_shallow(body);
            bind_plain_names(&params, body);
        }
        _ => {}
    }
}

/// [`bind_plain_names`] for the routine or loop `stmt` is.
// Cost: O(p * n), n = size of the body, p = its placeholders.
pub(super) fn bind_in_stmt(stmt: &mut Stmt) {
    match stmt {
        Stmt::SubDecl { params, body, .. } | Stmt::MethodDecl { params, body, .. } => {
            bind_plain_names(params, body);
        }
        Stmt::For {
            param,
            params,
            body,
            is_statement_modifier: false,
            ..
        } => {
            bind_plain_names(param.as_slice(), body);
            bind_plain_names(params, body);
        }
        _ => {}
    }
}
