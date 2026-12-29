//! The lean shape of a list-assigning declaration, `my ($a, $b) = EXPR`.
//!
//! The parser lowers such a declaration (`rakuast::signature_expand`) to a
//! synthetic block: the targets declared with their defaults, the staging
//! array `@__destructure_tmp__ = __mutsu_list_assign_rhs(EXPR)`, one
//! declaration per target reading its element, and finally the list of the
//! targets as the block's value. Two parts of that cost more than the work
//! they stand for:
//!
//! - the helper call went through the general by-name function dispatch
//!   (~11k instructions) to deitemize one value; a single positional argument
//!   now compiles to [`OpCode::ListAssignRhs`];
//! - in statement position the block's value (`($a, $b)`) was built and then
//!   sunk, which observes nothing: it is a List of variables just declared.
//!   [`Compiler::destructure_result_is_unobservable`] lets the sunk form skip
//!   it;
//! - when the RHS is a list of plain items (`($a, $b)`) or a ternary of two
//!   such lists, and every target is a plain predeclared scalar,
//!   [`Compiler::direct_destructure`] assigns the items straight into the
//!   targets: no helper, no staging array, no `Index` per target (#22591).
//!   A target that then holds a `Slip` has the list assigned after all.

use super::Compiler;
use crate::ast::{AssignOp, Expr, Stmt};
use crate::opcode::OpCode;
use crate::symbol::Symbol;

/// What [`Compiler::direct_destructure`] makes of a destructuring declaration.
pub(super) struct DirectDestructure {
    /// The declarations of the targets and the assignments of the items.
    pub(super) assigned: Vec<Stmt>,
    /// The targets (bare names) that hold a `Slip` when their item was one.
    pub(super) may_hold_slip: Vec<String>,
    /// The list assignment of the targets' values to the targets, for when one
    /// of them does hold a `Slip`.
    pub(super) spread: Vec<Stmt>,
    /// The statements after the assignment.
    pub(super) rest: Vec<Stmt>,
}

impl Compiler {
    /// Compile `__mutsu_list_assign_rhs(arg)` as `arg` followed by
    /// [`OpCode::ListAssignRhs`] when the call has one argument whose value
    /// the general call path would hand the helper unchanged: a call or a
    /// method call (not an accessor-shaped one, whose argument compile marks
    /// a container for `is rw` binding), a `gather`, or a variable (not an
    /// attribute). A Seq reaches the targets unread that way. Returns
    /// `false`, emitting nothing, for every other shape (a slip, a pair
    /// argument, an element or attribute read), which keep the call.
    // Cost: O(1), one `local_map` probe for a sigilless name.
    pub(super) fn try_compile_list_assign_rhs_op(&mut self, name: Symbol, args: &[Expr]) -> bool {
        let [arg] = args else {
            return false;
        };
        if !name.with_str(|n| n == "__mutsu_list_assign_rhs")
            || Self::is_named_arg_expr(arg)
            || Self::is_accessor_shaped_arg(arg)
        {
            return false;
        }
        let lean = match arg {
            Expr::Call { name, .. } => !name.with_str(|n| n.starts_with("__mutsu_")),
            Expr::MethodCall { .. } | Expr::ArrayVar(_) | Expr::Gather(_) => true,
            Expr::Var(name) => crate::value::attr_twigil_base(name).is_none(),
            Expr::BareWord(name) => self.local_map.contains_key(name.as_str()),
            _ => false,
        };
        if !lean {
            return false;
        }
        self.compile_expr(arg);
        // The call path turns a Pair argument into a positional one; the
        // helper then received (and returned) that positional pair.
        self.code.emit(OpCode::ContainerizePair);
        self.code.emit(OpCode::ListAssignRhs);
        true
    }

    /// Whether `stmt`, the last statement of a destructuring declaration's
    /// [`Stmt::DestructureGroup`] (`stmts`), is the group's result list made of plain
    /// reads of the declared variables, so that evaluating and sinking it is
    /// unobservable and the sunk form may omit it.
    // Cost: O(1) for any statement but a block's trailing list; O(n) for that
    // one, n = statements of the block plus the list's elements.
    pub(super) fn destructure_result_is_unobservable(stmts: &[Stmt], stmt: &Stmt) -> bool {
        // Cheapest first: the shape of `stmt`, then its position, then the
        // block's (a scan of its leading declarations).
        let Stmt::Expr(Expr::ArrayLiteral(items)) = stmt else {
            return false;
        };
        if !stmts.last().is_some_and(|last| std::ptr::eq(last, stmt)) {
            return false;
        }
        items.iter().all(|item| match item {
            Expr::Var(name) => crate::value::attr_twigil_base(name).is_none(),
            Expr::ArrayVar(_) | Expr::HashVar(_) => true,
            _ => false,
        })
    }

    /// The statements of a destructuring declaration `stmts` with the
    /// staging array taken out, when its shape allows it: the predeclared
    /// plain `$` targets, then `@__destructure_tmp__ =
    /// __mutsu_list_assign_rhs(RHS)`, then one `$t_i = @__destructure_tmp__[i]`
    /// per target in order, where RHS is a list of exactly as many plain
    /// items ([`Compiler::is_direct_destructure_item`]) or a ternary of two
    /// such lists. Each target is then assigned its item directly
    /// (`$t_i = item_i`; under a ternary, inside an `if`/`else` that evaluates
    /// the condition once). `None` for every other shape.
    ///
    /// Assigning item by item instead of evaluating the whole list first is
    /// the same, as a plain item cannot mention a target (that is checked),
    /// unless a variable or an element holds a `Slip`, which shifts the later
    /// items (`my ($x, $y) = $slip, 3`, #25484). The targets that may have got
    /// one are in [`DirectDestructure::may_hold_slip`].
    // Cost: O(n), n = statements plus the RHS's items.
    pub(super) fn direct_destructure(&self, stmts: &[Stmt]) -> Option<DirectDestructure> {
        let tmp_at = stmts.iter().position(
            |s| matches!(s, Stmt::VarDecl { name, .. } if name == "@__destructure_tmp__"),
        )?;
        let Stmt::VarDecl {
            expr: Expr::Call { name, args, .. },
            marks,
            type_constraint: None,
            bind: None,
            where_constraint: None,
            custom_traits,
            ..
        } = &stmts[tmp_at]
        else {
            return None;
        };
        if !name.with_str(|n| n == "__mutsu_list_assign_rhs")
            || !custom_traits.is_empty()
            || marks.bound
        {
            return None;
        }
        let [rhs] = args.as_slice() else {
            return None;
        };
        // The element steps: `$t_i = @__destructure_tmp__[i]`, i = 0, 1, ...
        let mut targets: Vec<&String> = Vec::new();
        let mut end = tmp_at + 1;
        while let Some(Stmt::Assign {
            name,
            expr,
            op: AssignOp::Assign,
            target_is_sigilless: false,
        }) = stmts.get(end)
        {
            let Expr::Index {
                target,
                index,
                is_positional: true,
                ..
            } = expr
            else {
                break;
            };
            let at_tmp = matches!(&**target, Expr::ArrayVar(t) if t == "__destructure_tmp__");
            let at_i =
                matches!(&**index, Expr::Literal(l) if l.as_int() == Some(targets.len() as i64));
            if !at_tmp || !at_i || name.starts_with(['@', '%', '&']) {
                return None;
            }
            targets.push(name);
            end += 1;
        }
        if targets.is_empty() {
            return None;
        }
        // Every target is predeclared before the staging array, and nothing
        // after the element steps reads the staging array.
        let predeclared = |t: &String| {
            stmts[..tmp_at]
                .iter()
                .any(|s| matches!(s, Stmt::VarDecl { name, .. } if name == t))
        };
        if !targets.iter().all(|t| predeclared(t)) {
            return None;
        }
        if stmts[end..]
            .iter()
            .any(|s| !matches!(s, Stmt::Expr(Expr::ArrayLiteral(items)) if items.iter().all(|i| matches!(i, Expr::Var(_)))))
        {
            return None;
        }
        let bare = |t: &str| t.strip_prefix('$').unwrap_or(t).to_string();
        let target_names: Vec<String> = targets.iter().map(|t| bare(t)).collect();
        let items_of = |list: &Expr| -> Option<Vec<Expr>> {
            let Expr::ArrayLiteral(items) = ungrouped(list) else {
                return None;
            };
            (items.len() == targets.len()
                && items
                    .iter()
                    .all(|i| Self::is_direct_destructure_item(i, &target_names)))
            .then(|| items.clone())
        };
        let mut may_hold_slip = vec![false; targets.len()];
        let mut assigns = |items: Vec<Expr>| -> Vec<Stmt> {
            for (at, item) in items.iter().enumerate() {
                may_hold_slip[at] |= self.item_may_be_slip(item);
            }
            targets
                .iter()
                .zip(items)
                .map(|(t, item)| Stmt::Assign {
                    name: (*t).clone(),
                    expr: item,
                    op: AssignOp::Assign,
                    target_is_sigilless: false,
                })
                .collect()
        };
        let direct = match ungrouped(rhs) {
            list @ Expr::ArrayLiteral(_) => assigns(items_of(list)?),
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => vec![Stmt::If {
                cond: (**cond).clone(),
                then_branch: assigns(items_of(then_expr)?),
                else_branch: assigns(items_of(else_expr)?),
                binding_var: None,
                is_statement_modifier: true,
                is_unless: false,
                with_kind: None,
            }],
            _ => return None,
        };
        let mut assigned = stmts[..tmp_at].to_vec();
        assigned.extend(direct);
        // The targets hold the items now, so the list is made of them.
        let mut spread = stmts[tmp_at..end].to_vec();
        if let Stmt::VarDecl {
            expr: Expr::Call { args, .. },
            ..
        } = &mut spread[0]
        {
            args[0] = Expr::ArrayLiteral(target_names.iter().cloned().map(Expr::Var).collect());
        }
        Some(DirectDestructure {
            assigned,
            may_hold_slip: target_names
                .into_iter()
                .zip(may_hold_slip)
                .filter_map(|(name, may)| may.then_some(name))
                .collect(),
            spread,
            rest: stmts[end..].to_vec(),
        })
    }

    /// Whether the plain destructuring item `item` may answer a `Slip`: a
    /// variable that is not declared with a type no Slip has, or an element.
    // Cost: O(1) expected.
    fn item_may_be_slip(&self, item: &Expr) -> bool {
        match item {
            Expr::Var(name) => self.local_types.get(name).is_none_or(|constraint| {
                matches!(
                    crate::type_smiley::strip_type_smiley(constraint),
                    "Any" | "Mu" | "Cool" | "List" | "Slip" | "Iterable" | "Positional"
                )
            }),
            Expr::Index { .. } => true,
            _ => false,
        }
    }

    /// Whether `item`, one element of a destructuring RHS list, is plain
    /// enough to assign straight into its target: a plain operand
    /// ([`Compiler::is_direct_destructure_operand`]) or an infix of two.
    /// Such an item yields one value and cannot observe the targets.
    // Cost: O(1) (the bare `targets` are few).
    fn is_direct_destructure_item(item: &Expr, targets: &[String]) -> bool {
        if let Expr::Binary { left, right, .. } = item {
            return Self::is_direct_destructure_operand(left, targets)
                && Self::is_direct_destructure_operand(right, targets);
        }
        Self::is_direct_destructure_operand(item, targets)
    }

    /// A literal, a scalar variable that is not one of the `targets` (bare
    /// names), or an element read `@a[i]` / `$a[i]` whose variable and index
    /// are such operands. Not recursive: anything deeper is not plain.
    // Cost: O(1) (the bare `targets` are few).
    fn is_direct_destructure_operand(item: &Expr, targets: &[String]) -> bool {
        let leaf = |e: &Expr| match e {
            Expr::Literal(_) => true,
            Expr::Var(name) => !targets.iter().any(|t| t == name),
            _ => false,
        };
        match item {
            Expr::Index {
                target,
                index,
                is_positional: true,
                ..
            } => (matches!(&**target, Expr::ArrayVar(_)) || leaf(target)) && leaf(index),
            other => leaf(other),
        }
    }
}

/// `expr` without its parentheses (`(($a, $b))` is the list `$a, $b`).
// Cost: O(depth).
fn ungrouped(mut expr: &Expr) -> &Expr {
    while let Expr::Grouped(inner) = expr {
        expr = inner;
    }
    expr
}
