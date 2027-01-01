//! The `for`-source and collected-tail helpers of the `for` lowering in
//! `control_for.rs`, split out to keep that file's size in check.

use super::*;

impl Compiler {
    /// Whether a `for` source could be an attribute-accessor read — a no-arg
    /// method call, by literal (`$obj.attr`) or dynamic (`$obj."$name"()`)
    /// name — and so can answer an accessor-ref marker with the attribute's
    /// container.
    pub(super) fn is_accessor_shaped_source(iterable: &Expr) -> bool {
        Self::is_accessor_shaped_arg(iterable) && matches!(iterable, Expr::MethodCall { .. })
            || matches!(
                iterable,
                Expr::DynamicMethodCall { args, modifier: None, .. } if args.is_empty()
            )
    }

    /// The variable whose *container* a value-collecting `for` body hands back,
    /// when the body's tail statement is a bare read of one.
    ///
    /// A Raku block's value is not decontainerized, so a collecting `for` whose
    /// body ends in `$g` gathers the `Scalar` container `$g` denotes and every
    /// collected slot reads it at the point the list is consumed — after the
    /// loop, so after each iteration's `temp` restore. `do for 1..2 { temp $g =
    /// 9; $g }` is therefore `(1 1)` and not `(9 9)`, and `do for 1..2 { $g =
    /// $g + 1; $g }` is `(3 3)` and not `(2 3)`. Decontainerizing the tail
    /// (`$g + 0`) opts back out, because that expression is a value.
    ///
    /// Returning the name here makes the loop tag it with `TagContainerRef`,
    /// which is the same signal `compile_expr_assign` already emits for a tail
    /// *assignment* (`do for 1..3 { $s += $_ }` → `(6 6 6)`); the VM re-reads
    /// every tagged slot once the loop is over.
    ///
    /// Only a container that outlives the iteration qualifies:
    ///
    /// - the loop's own parameters and the topic are rebound per iteration, so
    ///   `do for 1..3 -> $i { $i }` must stay `(1 2 3)`;
    /// - so is a `my` declared anywhere in the body, hence
    ///   `do for 1..3 { my $x = $_ * 2; $x }` is `(2 4 6)`. A `state`
    ///   declaration is the exception — its storage is one cell for the whole
    ///   loop, and raku collects it as one (`(6 6 6)`, not `(1 3 6)`);
    /// - a twigil'd or punctuation name (`$*d`, `$!a`, `$^a`, `$/`) is left
    ///   alone: those do not resolve through the plain env lookup the VM's
    ///   re-read uses, and nothing here has measured them.
    pub(super) fn collected_tail_container_name(
        body: &[Stmt],
        param: &Option<String>,
        params: &[String],
    ) -> Option<String> {
        let Some(Stmt::Expr(Expr::Var(name))) = body.last() else {
            return None;
        };
        // The value a declared return type gave, not the variable's container.
        if crate::ast::block_return::declared(body).is_some() {
            return None;
        }
        if name == "_"
            || !name.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
            || param.as_deref() == Some(name.as_str())
            || params.iter().any(|p| p == name)
        {
            return None;
        }
        let mut body_declared = std::collections::HashSet::new();
        crate::ast::collect_all_my_decl_names(body, &mut body_declared);
        if body_declared.contains(name.as_str()) && !outlives_pass(body, name) {
            return None;
        }
        Some(name.clone())
    }

    /// The body of the `for` whose values `stmt` copies: the right side of an
    /// assignment to an `@` or `%` variable. No container of the list is seen.
    // Cost: O(1), plus the parentheses around the loop.
    pub(super) fn copied_loop(stmt: &Stmt) -> Option<&[Stmt]> {
        let source = match stmt {
            Stmt::VarDecl {
                name,
                expr,
                bind: None,
                constant: None,
                marks,
                ..
            } if !marks.bound => (name, expr),
            Stmt::Assign {
                name,
                expr,
                op: AssignOp::Assign,
                target_is_sigilless: false,
            } => (name, expr),
            _ => return None,
        };
        let (name, expr) = source;
        if !name.starts_with(['@', '%']) {
            return None;
        }
        let Expr::DoStmt(source) = expr.peel_parens() else {
            return None;
        };
        match source.as_ref() {
            Stmt::For { body, .. } if !body.is_empty() => Some(body),
            _ => None,
        }
    }

    /// Let the end of a collecting loop's body take the value of the variable
    /// it answers instead of the variable's container
    /// ([`OpCode::GetLocalAsPassValue`]), when the pass declares that variable,
    /// untyped, and nothing in the body can hold on to it.
    // Cost: O(n), n = nodes of the body.
    pub(super) fn fuse_pass_value(&mut self, body: &[Stmt]) {
        let end = self.code.ops.len();
        let Some(
            [
                OpCode::GetLocal(slot),
                OpCode::WrapVarRef { slot: wrapped, .. },
                OpCode::CaptureVarCell,
            ],
        ) = end.checked_sub(3).map(|at| &self.code.ops[at..])
        else {
            return;
        };
        let slot = *slot;
        if slot != *wrapped {
            return;
        }
        let declared = body.iter().find_map(|stmt| match stmt {
            Stmt::VarDecl {
                name,
                type_constraint: None,
                is_state: false,
                is_our: false,
                is_dynamic: false,
                bind: None,
                constant: None,
                custom_traits,
                ..
            } if custom_traits.is_empty() && self.local_map.get(name.as_str()) == Some(&slot) => {
                Some(name)
            }
            _ => None,
        });
        if let Some(name) = declared
            && super::for_topic_alias::copied_topic_unobservable(body)
        {
            let name_idx = self.code.add_constant(Value::str(format!("${name}")));
            self.code.ops[end - 3] = OpCode::GetLocalAsPassValue { slot, name_idx };
        }
    }

    /// The declaration of a scalar that is all of the statement `tail`, in
    /// parentheses.
    // Cost: O(d), d = pairs of parentheses, plus the copy of the declaration.
    pub(super) fn parenthesized_declaration(tail: Option<&Stmt>) -> Option<Stmt> {
        let Some(Stmt::Expr(expr @ Expr::Grouped(_))) = tail else {
            return None;
        };
        match expr.peel_parens() {
            Expr::DoStmt(stmt)
                if matches!(&**stmt, Stmt::VarDecl { name, .. }
                    if !name.starts_with(['@', '%', '&'])) =>
            {
                Some((**stmt).clone())
            }
            _ => None,
        }
    }

    /// Whether the last statement of a value-collecting `for` body names a
    /// container that the list of the loop's values keeps: a variable of the
    /// body itself, which each pass makes anew, an element of a variable, or
    /// what a branch of an `if` answers. A variable of the code around the loop
    /// is [`Self::collected_tail_container_name`]; the topic and the parameters
    /// are values.
    // Cost: O(n), n = statements of the body.
    pub(super) fn collects_containers(&self, body: &[Stmt]) -> bool {
        if crate::ast::block_return::declared(body).is_some() {
            return false;
        }
        match body.last() {
            Some(
                Stmt::VarDecl { .. }
                | Stmt::If { .. }
                | Stmt::Given { .. }
                | Stmt::When { .. }
                | Stmt::Default(_)
                | Stmt::Block(_),
            ) => true,
            Some(Stmt::Assign { name, .. }) => declares_scalar(body, name),
            Some(Stmt::Expr(expr)) => match expr.peel_parens() {
                Expr::Var(name) => Self::is_dynamic_scalar(name) || declares_scalar(body, name),
                Expr::DoBlock { .. } => true,
                // A method answers for itself whether it hands out a container.
                Expr::BareWord(_) | Expr::MethodCall { .. } => false,
                expr => self.names_tail_container(expr) || self.is_container_choice(expr),
            },
            _ => false,
        }
    }
}

/// Whether `body` declares the scalar `name` with `my`, so that each pass has
/// its own.
// Cost: O(n), n = nodes of `body`.
fn declares_scalar(body: &[Stmt], name: &str) -> bool {
    let mut declared = std::collections::HashSet::new();
    crate::ast::collect_all_my_decl_names(body, &mut declared);
    declared.contains(name) && !outlives_pass(body, name)
}

/// Whether `body` declares `name` with `state` or `our`: one variable for all
/// passes.
// Cost: O(n), n = statements of `body`.
fn outlives_pass(body: &[Stmt], name: &str) -> bool {
    body.iter().any(|stmt| {
        matches!(stmt, Stmt::VarDecl { name: declared, is_state, is_our, .. }
            if (*is_state || *is_our) && declared == name)
    })
}
