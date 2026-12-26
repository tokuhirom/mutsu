use super::*;

impl Compiler {
    /// `(cond ?? $a !! $b)++` and `($x = EXPR)++`, and their `--` / prefix
    /// forms.
    ///
    /// A ternary yields the *container* of the branch it selects, so an
    /// increment through it updates that variable:
    /// `($test.ok ?? $!passed !! $!failed)++` (TAP's `State.handle-entry`).
    /// Desugar to `cond ?? $a++ !! $b++`, mirroring the assignment form
    /// (`(cond ?? $a !! $b) = rhs`, see `ternary_branch_assign`): only the
    /// selected branch is touched, and a nested selector on a branch is
    /// distributed the same way. Returns false when `expr` is neither form.
    // Cost: O(1) per selector level (compile time).
    pub(super) fn compile_incdec_through_ternary(
        &mut self,
        expr: &Expr,
        op: TokenKind,
        postfix: bool,
    ) -> bool {
        // `$x.item++` steps `$x`.
        if let Some(source) = Self::container_behind_item(expr) {
            self.compile_expr(&Self::incdec_of(Box::new(source.clone()), &op, postfix));
            return true;
        }
        let is_dynamic_entry = matches!(
            expr.peel_parens(),
            Expr::Index { target, .. }
                if matches!(target.as_ref(), Expr::PseudoStash(stash) if stash == "DYNAMIC::")
        );
        if (is_dynamic_entry
            || matches!(
                expr.peel_parens(),
                Expr::SymbolicDerefAssign { .. }
                    | Expr::LvalueCall { .. }
                    | Expr::CompoundAssign { .. }
            ))
            && let Some(source) = self.symbolic_container_source(expr)
        {
            // `DYNAMIC::{$k}++`, `($::($n) = 4)++`, `(($c ?? $a !! $b) = 4)++`, `($k //= 3)++`
            self.compile_expr(&Self::incdec_of(Box::new(source), &op, postfix));
            return true;
        }
        if let Some(name) = Self::assigned_scalar_name(expr) {
            // An assignment yields the scalar it assigned to, so
            // `($x = 6)++` / `++($x = 6)` / `($ = 1)++` run the assignment and
            // then increment that scalar (#18840), like the method-call form
            // (`($x = EXPR).push`).
            let var = Box::new(Expr::Var(name.to_string()));
            self.compile_expr(expr);
            self.code.emit(OpCode::Pop);
            self.compile_expr(&Self::incdec_of(var, &op, postfix));
            return true;
        }
        if let Some(var) = Self::bound_scalar(expr) {
            // `(my $c := $b)++`, `($c := $b)++`: a bind yields the container
            // it bound (#23261).
            self.compile_expr(expr);
            self.code.emit(OpCode::Pop);
            self.compile_expr(&Self::incdec_of(Box::new(var), &op, postfix));
            return true;
        }
        if let Some(desugared) = Self::element_assign_incdec(expr.peel_parens(), &op, postfix) {
            self.compile_expr(&desugared);
            return true;
        }
        if let Some(element) = self.core_list_cells(
            expr.peel_parens(),
            super::list_item_cells::element_of_containers,
        ) {
            self.compile_expr(&Self::incdec_of(Box::new(element), &op, postfix));
            return true;
        }
        // `($k // 3)++`: a left operand that is no variable is refused below.
        if matches!(expr.peel_parens(), Expr::Binary { left, .. } if Self::choice_reads_twice(left))
            && self.compile_container_choice(expr, |c, arm| {
                c.compile_expr(&Self::incdec_of(
                    Box::new(arm.peel_parens().clone()),
                    &op,
                    postfix,
                ));
            })
        {
            return true;
        }
        // `($o.attr // 3)++`: the accessor is called once, so the container
        // chosen gets a name.
        if matches!(expr.peel_parens(), Expr::Binary { .. }) && self.is_container_choice(expr) {
            self.compile_with_chosen(expr, |chosen| {
                Self::incdec_of(Box::new(chosen), &op, postfix)
            });
            return true;
        }
        let Some(desugared) = Self::distribute_incdec(expr.peel_parens(), &op, postfix) else {
            return false;
        };
        self.compile_expr(&desugared);
        true
    }

    /// Compile what `used` makes of a variable bound to the container the
    /// conditional `choice` chooses.
    // Cost: O(n), n = nodes of the conditional and of what `used` makes.
    pub(super) fn compile_with_chosen(&mut self, choice: &Expr, used: impl FnOnce(Expr) -> Expr) {
        let name = Self::next_incdec_temp("chosen");
        let mut decl = Self::incdec_temp_decl(&name, choice.clone());
        if let Stmt::VarDecl {
            bind,
            has_initializer,
            ..
        } = &mut decl
        {
            *bind = Some(crate::ast::bind_decl::BindKind::Scalar);
            *has_initializer = false;
        }
        self.compile_expr(&Expr::desugar_block(vec![
            crate::ast::var_marks::with_bound_mark(decl),
            Stmt::Expr(used(Expr::Var(name))),
        ]));
    }

    /// A temporary's name, unique per compile so a nested form cannot capture
    /// an outer one's.
    // Cost: O(1).
    fn next_incdec_temp(what: &str) -> String {
        static NEXT_TEMP: std::sync::atomic::AtomicUsize = std::sync::atomic::AtomicUsize::new(0);
        let id = NEXT_TEMP.fetch_add(1, std::sync::atomic::Ordering::Relaxed);
        format!("__mutsu_incdec_{what}_{id}")
    }

    /// `my $name = expr`.
    // Cost: O(1).
    fn incdec_temp_decl(name: &str, expr: Expr) -> Stmt {
        Stmt::VarDecl {
            marks: Default::default(),
            anonymous: true,
            name: name.to_string(),
            expr,
            type_constraint: None,
            is_state: false,
            is_our: false,
            is_dynamic: false,
            is_export: false,
            export_tags: Vec::new(),
            custom_traits: Vec::new(),
            has_initializer: true,
            constant: None,
            bind: None,
            where_constraint: None,
        }
    }

    /// The scalar a bind expression names: `($x := EXPR)`, `(my $x := EXPR)`
    /// or `(my \x = $y)`.
    // Cost: O(d), d = nesting depth of the parentheses.
    fn bound_scalar(expr: &Expr) -> Option<Expr> {
        let scalar = |name: &str| !name.starts_with(['@', '%', '&']) && !name.contains("::");
        match expr.peel_parens() {
            Expr::AssignExpr {
                name,
                is_bind: true,
                ..
            } if scalar(name) => Some(Expr::Var(name.clone())),
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::BindGroup(inner) => match inner.as_slice() {
                    [Stmt::VarDecl { name, marks, .. }] if marks.sigilless_decl => {
                        Some(Expr::BareWord(name.clone()))
                    }
                    [Stmt::VarDecl { name, .. }] if scalar(name) => Some(Expr::Var(name.clone())),
                    _ => None,
                },
                // `(my $x += 1)++`
                stmt => match crate::ast::decl_compound_assign::declared(stmt) {
                    Some(Stmt::VarDecl { name, .. }) if scalar(name) => {
                        Some(Expr::Var(name.clone()))
                    }
                    _ => None,
                },
            },
            _ => None,
        }
    }

    /// `(@a[i] = v)++` / `(%h<k> = v)++` and the other forms: an element
    /// assignment yields the element's container (#18884). Desugars to
    /// `do { my $idx = i; @a[$idx] = v; @a[$idx]++ }`, so the subscript is
    /// evaluated once (`(@a[$i++] = 1)++` moves `$i` once). The target must
    /// be a plain variable, which naming twice cannot change; any other
    /// target is left to the general path.
    // Cost: O(1) (compile time).
    fn element_assign_incdec(expr: &Expr, op: &TokenKind, postfix: bool) -> Option<Expr> {
        let Expr::IndexAssign {
            target,
            index,
            value,
            is_positional,
            spelling,
        } = expr
        else {
            return None;
        };
        if !matches!(
            target.as_ref(),
            Expr::ArrayVar(_) | Expr::HashVar(_) | Expr::Var(_)
        ) {
            return None;
        }
        // A literal subscript (`%h<k>`, `@a[0]`) reads the same twice; any
        // other is bound once to a temporary, unique per compile so a nested
        // form cannot capture an outer one's.
        let (index_expr, decl) = if matches!(index.as_ref(), Expr::Literal(_)) {
            (index.as_ref().clone(), None)
        } else {
            let name = Self::next_incdec_temp("index");
            let decl = Self::incdec_temp_decl(&name, index.as_ref().clone());
            (Expr::Var(name), Some(decl))
        };
        let assign = Expr::IndexAssign {
            target: target.clone(),
            index: Box::new(index_expr.clone()),
            value: value.clone(),
            is_positional: *is_positional,
            spelling: *spelling,
        };
        let element = Expr::Index {
            target: target.clone(),
            index: Box::new(index_expr),
            is_positional: *is_positional,
            spelling: *spelling,
        };
        let mut body: Vec<Stmt> = decl.into_iter().collect();
        body.push(Stmt::Expr(assign));
        body.push(Stmt::Expr(Self::incdec_of(Box::new(element), op, postfix)));
        Some(Expr::DoBlock {
            body,
            label: None,
            origin: crate::ast::DoBlockOrigin::SourceBlock,
        })
    }

    /// `expr++` / `++expr` (or the `--` forms) as an expression.
    // Cost: O(1) (compile time).
    pub(super) fn incdec_of(expr: Box<Expr>, op: &TokenKind, postfix: bool) -> Expr {
        if postfix {
            Expr::PostfixOp {
                op: op.clone(),
                expr,
            }
        } else {
            Expr::Unary {
                op: op.clone(),
                expr,
                word: false,
            }
        }
    }

    // Cost: O(1) (compile time).
    fn distribute_incdec(expr: &Expr, op: &TokenKind, postfix: bool) -> Option<Expr> {
        let Expr::Ternary {
            cond,
            then_expr,
            else_expr,
        } = expr
        else {
            return None;
        };
        let branch = |e: &Expr| {
            // A nested selector on a branch is distributed when this
            // wrapped branch is compiled in turn.
            Self::incdec_of(Box::new(e.peel_parens().clone()), op, postfix)
        };
        Some(Expr::Ternary {
            cond: cond.clone(),
            then_expr: Box::new(branch(then_expr)),
            else_expr: Box::new(branch(else_expr)),
        })
    }
}
