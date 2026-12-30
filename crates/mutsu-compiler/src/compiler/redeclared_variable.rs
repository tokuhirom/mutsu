//! A `my` that names a variable its scope has already (#24918).

use super::*;
use crate::ast::AssignOp;
use crate::ast::var_marks::{Redeclares, TermMark, VarMarks};

impl Compiler {
    /// What the declaration `stmt` does when it names a parameter or variable
    /// of its own scope again: it makes no variable, its type and traits say
    /// nothing, and an initializer is assigned to the one that is there.
    /// `None` for a declaration that makes one: `:=`, `state`, `our`, a
    /// constant, a shape or a `where`.
    // Cost: O(1), plus O(n) to copy an initializer, n = its nodes.
    pub(super) fn redeclared_variable(&self, stmt: &Stmt) -> Option<Redeclared> {
        let Stmt::VarDecl {
            name,
            expr,
            is_state: false,
            is_our: false,
            has_initializer,
            type_constraint,
            constant: None,
            bind: None,
            marks,
            where_constraint: None,
            ..
        } = stmt
        else {
            return None;
        };
        let known = match marks.redeclares {
            Redeclares::No => false,
            // A native type makes a native variable of the parameter's value.
            Redeclares::Parameter => !is_native(type_constraint.as_deref()),
            Redeclares::Variable => {
                self.my_vars_current_scope.contains(name)
                    || self.redeclared_params.contains(name)
                    || self.bound_vars_current_scope.contains(name)
            }
        };
        let shaped = crate::ast::shaped_decl::split(expr).is_some();
        (known && !shaped && makes_no_container(marks)).then(|| Redeclared {
            name: name.clone(),
            value: has_initializer.then(|| expr.clone()),
        })
    }

    /// `try my $e = INIT` as the declaration of `$e` and the assignment, which
    /// the `try` guards: `$e` is there, without a value, when INIT dies.
    /// Compiles the declaration here and answers the body that is left.
    /// `None` for any other `try` body.
    // Cost: O(n), n = AST nodes of the declaration (it is cloned).
    pub(super) fn declare_ahead_of_try(&mut self, body: &[Stmt]) -> Option<Vec<Stmt>> {
        let [Stmt::Expr(prefixed)] = body else {
            return None;
        };
        let Expr::DoStmt(decl) = prefixed.peel_parens() else {
            return None;
        };
        let Stmt::VarDecl {
            name,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            has_initializer: true,
            type_constraint,
            custom_traits,
            constant: None,
            bind: None,
            where_constraint: None,
            marks,
            ..
        } = &**decl
        else {
            return None;
        };
        if marks.redeclares != Redeclares::No
            || !makes_no_container(marks)
            || !custom_traits.is_empty()
            || is_native(type_constraint.as_deref())
            // The value of a coercion type is made by the initializer.
            || type_constraint.as_deref().is_some_and(|ty| ty.contains('('))
            || !name.starts_with(char::is_alphabetic)
        {
            return None;
        }
        let mut ahead = (**decl).clone();
        if let Stmt::VarDecl {
            expr,
            has_initializer,
            ..
        } = &mut ahead
        {
            *expr = Expr::Literal(crate::ast::Literal::NIL);
            *has_initializer = false;
        }
        self.compile_stmt(&ahead);
        let mut assigned = (**decl).clone();
        if let Stmt::VarDecl { marks, .. } = &mut assigned {
            marks.redeclares = Redeclares::Variable;
        }
        Some(vec![Stmt::Expr(Expr::DoStmt(Box::new(assigned)))])
    }

    /// `my \b = ($v := $y)` binds the container `$v` is bound to: the inner
    /// bind runs first, and its variable is what the declaration binds.
    /// Answers whether `stmt` was such a declaration.
    // Cost: O(n), n = AST nodes of the declaration (it is cloned).
    pub(super) fn compile_declaration_bound_to_bind(&mut self, stmt: &Stmt) -> bool {
        let Stmt::VarDecl {
            name,
            expr,
            marks,
            bind,
            ..
        } = stmt
        else {
            return false;
        };
        if !(marks.sigilless_decl || bind.is_some()) || name.starts_with(['@', '%', '&']) {
            return false;
        }
        let Some(bound) = super::container_identity::bound_scalar(expr) else {
            return false;
        };
        // Not as a statement: sinking the value would run a Proxy's FETCH.
        self.compile_expr(expr);
        self.code.emit(OpCode::Pop);
        let mut decl = stmt.clone();
        if let Stmt::VarDecl { expr, marks, .. } = &mut decl {
            *expr = bound;
            // As the lowering marks a declaration bound to a variable.
            marks.bound = true;
            if marks.sigilless_decl {
                marks.term = TermMark::Bound;
            }
        }
        self.compile_stmt(&Stmt::BindGroup(vec![decl]));
        true
    }

    /// `my int $x` beside a parameter `$x`: a native variable that starts with
    /// the parameter's value and, unlike the parameter, is writable. The value
    /// is kept (compiled here) before the declaration, which the answer is,
    /// takes the parameter's place. `None` for any other statement.
    // Cost: O(n), n = AST nodes of the declaration (it is cloned).
    pub(super) fn native_redeclaration(&mut self, stmt: &Stmt) -> Option<Stmt> {
        let Stmt::VarDecl {
            marks,
            type_constraint,
            ..
        } = stmt
        else {
            return None;
        };
        if marks.redeclares != Redeclares::Parameter || !is_native(type_constraint.as_deref()) {
            return None;
        }
        let mut own = stmt.clone();
        let Stmt::VarDecl {
            name,
            expr,
            has_initializer,
            marks,
            ..
        } = &mut own
        else {
            return None;
        };
        marks.redeclares = Redeclares::No;
        if !*has_initializer && name.starts_with(char::is_alphabetic) {
            let kept = format!("__mutsu_param_{name}");
            *expr = Expr::Var(name.clone());
            *has_initializer = true;
            let parameter = std::mem::replace(name, kept.clone());
            self.compile_stmt(&own);
            if let Stmt::VarDecl { name, expr, .. } = &mut own {
                *name = parameter;
                *expr = Expr::Var(kept);
            }
        }
        Some(own)
    }

    /// Whether the variable `name` of this scope is an `@` or `%` that was
    /// bound, as a parameter is, so that it need not be an `Array` or a `Hash`.
    // Cost: O(1).
    fn may_hold_a_list(&self, name: &str) -> bool {
        name.starts_with(['@', '%'])
            && (self.bound_vars_current_scope.contains(name)
                || !self.my_vars_current_scope.contains(name))
    }

    /// Makes `name` another name of the placeholder parameter it declares
    /// again, whose own name has a twigil (`@^a`, `$:a`). A plain `$a` after a
    /// `$^a` is read as the parameter already (`placeholder_name_for`).
    // Cost: O(n), n = the length of `name`.
    fn bind_to_placeholder(&mut self, name: &str) {
        let (sigil, bare) = match name.strip_prefix(['@', '%', '&']) {
            Some(bare) => (&name[..1], bare),
            None => ("", name),
        };
        let parameter = ["^", ":"]
            .into_iter()
            .filter(|twigil| !(sigil.is_empty() && *twigil == "^"))
            .map(|twigil| format!("{sigil}{twigil}{bare}"))
            .find(|parameter| self.local_map.contains_key(parameter));
        if let Some(parameter) = parameter
            && !self.local_map.contains_key(name)
        {
            self.alloc_local(name);
            self.compile_stmt(&Stmt::Expr(Expr::AssignExpr {
                name: name.to_string(),
                expr: Box::new(crate::ast::temporize::variable_expr(&parameter)),
                is_bind: true,
            }));
        }
    }

    /// Compile the declaration `again` as a statement.
    // Cost: O(n), n = AST nodes of the initializer.
    pub(super) fn compile_redeclaration(&mut self, again: Redeclared) {
        self.bind_to_placeholder(&again.name);
        self.redeclared_params.insert(again.name.clone());
        if let Some(expr) = again.value {
            if self.may_hold_a_list(&again.name) {
                self.compile_stmt(&Stmt::Expr(store_first_value(&again.name, expr)));
                return;
            }
            self.compile_stmt(&Stmt::Assign {
                name: again.name,
                expr,
                op: AssignOp::Assign,
                target_is_sigilless: false,
            });
        }
    }

    /// Compile the declaration `again` as a term: the variable.
    // Cost: O(n), n = AST nodes of the initializer.
    pub(super) fn compile_redeclaration_term(&mut self, again: Redeclared) {
        self.bind_to_placeholder(&again.name);
        self.redeclared_params.insert(again.name.clone());
        match again.value {
            Some(expr) if self.may_hold_a_list(&again.name) => {
                self.compile_expr(&store_first_value(&again.name, expr));
            }
            Some(expr) => self.compile_expr(&Expr::AssignExpr {
                name: again.name,
                expr: Box::new(expr),
                is_bind: false,
            }),
            None => self.compile_expr(&match again.name.strip_prefix('&') {
                Some(routine) => Expr::CodeVar(routine.to_string()),
                None => crate::ast::temporize::variable_expr(&again.name),
            }),
        }
    }
}

/// A variable declared again, and what the declaration assigns to it.
pub(super) struct Redeclared {
    name: String,
    value: Option<Expr>,
}

/// The declaration's `= expr` of an `@` or `%` variable: a `STORE` that may fill
/// a `List`, a `Seq` or a `Map` too, which a plain assignment refuses.
// Cost: O(1).
fn store_first_value(name: &str, expr: Expr) -> Expr {
    let literal = |v| Box::new(Expr::Literal(v));
    let initialize = Expr::Binary {
        left: literal(Value::str_from("INITIALIZE").into()),
        op: TokenKind::FatArrow,
        right: literal(Value::TRUE.into()),
        form: crate::ast::BinaryForm::ColonPairTrue,
    };
    Expr::MethodCall {
        target: Box::new(crate::ast::temporize::variable_expr(name)),
        name: crate::sym!("STORE"),
        args: vec![Expr::Grouped(Box::new(expr)), initialize],
        modifier: None,
        quoted: false,
        sugar: false,
    }
}

/// Whether `constraint` is a native type (`int`, `num`, `str`).
// Cost: O(|constraint|).
fn is_native(constraint: Option<&str>) -> bool {
    constraint.is_some_and(crate::native_types::is_native_type_name)
}

/// Whether no mark of a declaration asks for a container of its own.
// Cost: O(1).
fn makes_no_container(marks: &VarMarks) -> bool {
    !marks.bound
        && !marks.shaped
        && !marks.sigilless_decl
        && !marks.method_assign_decl
        && !marks.begin_static
        && !marks.static_bind_half
        && !marks.static_half
        && !marks.pointy_param
        && !marks.pointy_copy
        && !marks.pointy_native_param
        && !marks.loop_param
        && marks.term == TermMark::No
}
