//! `my $.x` inside a routine or block of a package body: a lexical plus a
//! generated accessor method.
//!
//! Rakudo reads `my $.name` as a `my`-scoped variable whose declaration also
//! generates a method `name` in the enclosing package, returning that
//! variable. Inside a method body it is therefore *not* an attribute:
//!
//! ```raku
//! class C {
//!     has $.a is rw = 1;
//!     method m { my $.a = 5; say $.a; say $!a }  # 5, then 1
//! }
//! ```
//!
//! The generated method takes precedence over the attribute's automatic
//! accessor (`self.a` and `$c.a` read the lexical), and the lexical itself is
//! not reachable as `$a` (rakudo names it `$.a`). Parser::FreeXL::Native's
//! `my $.active_sheet = ...` next to `has Str $.active_sheet is rw` is the
//! real-world shape (#20845).
//!
//! [`expand`] rewrites such a declaration into the two statements rakudo
//! means: the variable declaration, and a `method name() is rw { $.name }`
//! closing over it. [`super::nested_methods::hoist`] then installs the method
//! in the package like any other method declared in a nested block, closing
//! over the routine's latest run. A `my $.x` written directly in the package
//! body is a class-level attribute and is not rewritten here.

use crate::ast::{Expr, HashSpelling, Stmt};

/// The two statements a nested `my $.name` declaration stands for, or `None`
/// when `stmt` is not one this rewrite covers (`has`, `our`, a private
/// `my $!x`, or a binding `my $.x := ...`).
// Cost: O(1) beyond cloning the declaration's initializer and constraints.
pub fn expand(stmt: &Stmt) -> Option<[Stmt; 2]> {
    let Stmt::HasDecl {
        name,
        is_public: true,
        default,
        type_constraint,
        type_smiley,
        sigil,
        where_constraint,
        is_my: true,
        is_our: false,
        default_is_bind: false,
        ..
    } = stmt
    else {
        return None;
    };
    // Rakudo names the lexical `$.name`, which no source can read back (it
    // means `self.name`); a `#` gives the minted name the same property, as
    // `ast::anon_state`'s do, so it never collides with a plain `$name`. It
    // starts lowercase: the nested-method capture keeps only names
    // `env::is_plain_user_lexical` accepts (an uppercase scalar is dropped,
    // #20866).
    let lexical = format!("lexical-accessor#{}", name.resolve());
    let var_name = match sigil {
        '@' | '%' => format!("{sigil}{lexical}"),
        _ => lexical.clone(),
    };
    let type_constraint = match (type_constraint, type_smiley) {
        (Some(ty), Some(smiley)) => Some(format!("{ty}:{smiley}")),
        (ty, _) => ty.clone(),
    };
    let has_initializer = default.is_some();
    let expr = match (default, sigil) {
        (Some(expr), _) => expr.clone(),
        (None, '@') => Expr::Literal(crate::ast::Literal::empty_array()),
        (None, '%') => Expr::Hash(Vec::new(), HashSpelling::Composer),
        (None, _) => Expr::Literal(crate::ast::Literal::NIL),
    };
    let decl = Stmt::VarDecl {
        marks: crate::ast::var_marks::VarMarks {
            accessor_of: Some(Box::new(stmt.clone())),
            ..Default::default()
        },
        anonymous: false,
        name: var_name,
        expr,
        type_constraint,
        is_state: false,
        is_our: false,
        is_dynamic: false,
        is_export: false,
        export_tags: Vec::new(),
        custom_traits: Vec::new(),
        has_initializer,
        constant: None,
        bind: None,
        where_constraint: where_constraint.clone(),
    };
    let read = match sigil {
        '@' => Expr::ArrayVar(lexical),
        '%' => Expr::HashVar(lexical),
        _ => Expr::Var(lexical),
    };
    let accessor = Stmt::MethodDecl {
        value_prototype: None,
        name: *name,
        name_expr: None,
        params: Vec::new(),
        param_defs: Vec::new(),
        body: vec![Stmt::Expr(read)],
        multi: false,
        // Rakudo's generated accessor hands back the variable's container:
        // `$obj.name = 5` writes the lexical.
        is_rw: true,
        is_raw: false,
        is_private: false,
        is_our: false,
        is_my: false,
        is_submethod: false,
        return_type: None,
        is_default_candidate: false,
        deprecated_message: None,
        handles: Vec::new(),
        custom_traits: Vec::new(),
        is_hidden_from_backtrace: false,
        is_export: false,
        export_tags: Vec::new(),
        nested_capture_index: None,
        nested_capture_names: Vec::new(),
        nested_capture_subs: Vec::new(),
        spans: None,
    };
    Some([decl, accessor])
}

/// The inverse of [`expand`] over one statement list: each expanded lexical
/// becomes the `my $.x` declaration it came from again, and the accessor
/// declaration (or its nested-method marker) and any synthesized tail read
/// after it are dropped.
// Cost: O(n), n = statements of `body`.
pub fn collapse(body: &mut Vec<Stmt>) {
    let expanded =
        |stmt: &Stmt| matches!(stmt, Stmt::VarDecl { marks, .. } if marks.accessor_of.is_some());
    if !body.iter().any(expanded) {
        return;
    }
    let mut out = Vec::with_capacity(body.len());
    let mut stmts = std::mem::take(body).into_iter().peekable();
    while let Some(stmt) = stmts.next() {
        if let Stmt::VarDecl { marks, name, .. } = &stmt
            && let Some(original) = &marks.accessor_of
        {
            out.push(original.as_ref().clone());
            // The accessor `expand` put right after it.
            stmts.next();
            if matches!(stmts.peek(), Some(Stmt::Expr(Expr::Var(read))) if read == name)
                || matches!(stmts.peek(), Some(Stmt::Expr(Expr::ArrayVar(read))) if name.strip_prefix('@') == Some(read))
                || matches!(stmts.peek(), Some(Stmt::Expr(Expr::HashVar(read))) if name.strip_prefix('%') == Some(read))
            {
                stmts.next();
            }
            continue;
        }
        out.push(stmt);
    }
    *body = out;
}
