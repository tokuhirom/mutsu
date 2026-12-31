//! Carry loop-local `my`/`state` bindings through the loop's scope exit to
//! LAST, which rakudo runs in the last iteration's lexical scope.

use super::*;

impl Compiler {
    /// The loop restores shadowed bindings before the lowered LAST body
    /// runs. Capture each container a body-level `my` or `state` declares as
    /// soon as it is initialized, so the phaser sees the last iteration's
    /// variable (not an outer one of the same name) and an explicit `last`
    /// also leaves that container available to it.
    ///
    /// Each iteration first binds the capture to a fresh container declared
    /// like the variable (same type, traits, no initializer): an iteration
    /// that leaves before the declaration runs (`last; my Int $p = 1;`)
    /// gives LAST that iteration's not-yet-initialized variable -- the type
    /// object `Int` -- as in rakudo, not the previous iteration's value or
    /// the capture's own `Any`.
    // Cost: O(s), s = the body's top-level statements.
    pub(super) fn capture_loop_last_state(
        &mut self,
        body: &mut Vec<Stmt>,
        pre: &mut Vec<Stmt>,
        bindings: &mut Vec<Stmt>,
    ) {
        let mut fresh = Vec::new();
        for stmt in body.iter_mut() {
            let Some(declared) = declaration_of(stmt) else {
                continue;
            };
            let Stmt::VarDecl {
                name,
                is_dynamic: false,
                is_our: false,
                anonymous: false,
                constant: None,
                ..
            } = declared
            else {
                continue;
            };
            if name.starts_with('&') {
                continue;
            }
            let name = name.clone();
            let tmp = self.next_tmp_name("__mutsu_loop_last_state_");
            let tmp = if let Some(sigil) = name.chars().next().filter(|c| matches!(c, '@' | '%')) {
                format!("{sigil}{}", &tmp[1..])
            } else {
                tmp
            };
            pre.push(Self::loop_last_state_decl(tmp.clone(), None));
            // A `state` variable is one container across iterations: the
            // previous iteration's capture already is this one's.
            let is_state_decl = matches!(declared, Stmt::VarDecl { is_state: true, .. });
            let fresh_name = self.next_tmp_name("__mutsu_loop_last_fresh_");
            let fresh_name = match name.chars().next() {
                Some(sigil @ ('@' | '%')) => format!("{sigil}{}", &fresh_name[1..]),
                _ => fresh_name,
            };
            let mut fresh_decl = declared.clone();
            if let Stmt::VarDecl {
                name: decl_name,
                expr,
                has_initializer,
                bind,
                is_state,
                type_constraint,
                ..
            } = &mut fresh_decl
            {
                // What the declaration holds before it is assigned: an
                // empty Array / Hash, a native's zero, else the type object.
                *expr = crate::parser::default_decl_expr(
                    fresh_name.starts_with('@'),
                    fresh_name.starts_with('%'),
                    None,
                    type_constraint.as_deref(),
                );
                *decl_name = fresh_name.clone();
                *has_initializer = false;
                *bind = None;
                *is_state = false;
            }
            if !is_state_decl {
                fresh.push(fresh_decl);
                fresh.push(Stmt::Assign {
                    name: tmp.clone(),
                    expr: Expr::Var(fresh_name),
                    op: AssignOp::Bind,
                    target_is_sigilless: false,
                });
            }
            bindings.push(crate::ast::bind_decl::expand(Self::loop_last_state_decl(
                name.clone(),
                Some(Expr::Var(tmp.clone())),
            )));
            let capture = Stmt::Assign {
                name: tmp,
                expr: Expr::Var(name),
                op: AssignOp::Bind,
                target_is_sigilless: false,
            };
            let decl = std::mem::replace(stmt, Stmt::SyntheticBlock(Vec::new()));
            *stmt = Stmt::SyntheticBlock(vec![decl, capture]);
        }
        if !fresh.is_empty() {
            body.splice(0..0, fresh);
        }
    }

    fn loop_last_state_decl(name: String, source: Option<Expr>) -> Stmt {
        let has_initializer = source.is_some();
        let expr = source.unwrap_or_else(|| {
            crate::parser::default_decl_expr(
                name.starts_with('@'),
                name.starts_with('%'),
                None,
                None,
            )
        });
        let bind = (has_initializer && crate::ast::bind_decl::is_scalar_bind_name(&name))
            .then_some(crate::ast::bind_decl::BindKind::Scalar);
        Stmt::VarDecl {
            marks: Default::default(),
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
}

/// The declaration that `stmt` is, one that binds (`my $x := 5`) included.
// Cost: O(1).
fn declaration_of(stmt: &Stmt) -> Option<&Stmt> {
    match stmt {
        Stmt::VarDecl { .. } => Some(stmt),
        Stmt::ReadonlyBindGroup(group) | Stmt::BindGroup(group) => group
            .iter()
            .take(2)
            .find(|part| matches!(part, Stmt::VarDecl { bind: Some(_), .. })),
        _ => None,
    }
}
