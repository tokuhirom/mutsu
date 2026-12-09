//! Carry loop-local `my`/`state` bindings through the loop's scope exit to
//! LAST, which rakudo runs in the last iteration's lexical scope.

use super::*;

impl Compiler {
    /// The loop restores shadowed bindings before the lowered LAST body
    /// runs. Capture each container a body-level `my` or `state` declares as
    /// soon as it is initialized, so the phaser sees the last iteration's
    /// variable (not an outer one of the same name) and an explicit `last`
    /// also leaves that container available to it.
    // Cost: O(s), s = the body's top-level statements.
    pub(super) fn capture_loop_last_state(
        &mut self,
        body: &mut [Stmt],
        pre: &mut Vec<Stmt>,
        bindings: &mut Vec<Stmt>,
    ) {
        for stmt in body {
            let Stmt::VarDecl {
                name,
                is_dynamic: false,
                is_our: false,
                anonymous: false,
                constant: None,
                ..
            } = stmt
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
    }

    fn loop_last_state_decl(name: String, source: Option<Expr>) -> Stmt {
        let has_initializer = source.is_some();
        let bind = (has_initializer && crate::ast::bind_decl::is_scalar_bind_name(&name))
            .then_some(crate::ast::bind_decl::BindKind::Scalar);
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: false,
            name,
            expr: source.unwrap_or(Expr::Literal(Value::NIL)),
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
