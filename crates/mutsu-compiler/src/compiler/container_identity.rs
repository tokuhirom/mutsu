//! Container identity: `=:=` and `nqp::eqaddr`.
//!
//! Rakudo defines `infix:<=:=>` as `nqp::eqaddr` of its raw operands, so the
//! two are one primitive: are the operands, *as given* (a `$` variable is its
//! Scalar, an `@` variable its Array, an element its container), the same
//! object? `nqp::eqaddr` is that answer as an int (#17620). The compiler keeps
//! what it knows about each operand's binding and picks the opcode that can
//! decide it; the opcodes are in `vm/vm_comparison_container_ops.rs`.

use super::*;
use crate::ast::var_marks::TermMark;

/// `CORE::<&uc>` spelled as the routine variable `&CORE::uc`.
// Cost: O(l), l = the length of the name.
fn setting_routine(operand: &Expr) -> Option<Expr> {
    let Expr::Index { target, index, .. } = operand.peel_parens() else {
        return None;
    };
    let Expr::PseudoStash(stash) = target.as_ref() else {
        return None;
    };
    let Expr::Literal(key) = index.as_ref() else {
        return None;
    };
    let bare = key.as_str()?.strip_prefix('&')?;
    (stash == "CORE::" && !bare.is_empty()).then(|| Expr::CodeVar(format!("CORE::{bare}")))
}

/// The scalar that `operand` binds or assigns: `e` for `(my $e := X)`,
/// `(my $e = X)`, `($e := X)` and `($e = X)`, and the term of
/// `(my \\e := X)`.
// Cost: O(l), l = the length of the name.
fn stored_scalar(operand: &Expr) -> Option<Expr> {
    let name = match operand.peel_parens() {
        Expr::AssignExpr { name, .. } => name,
        Expr::DoStmt(stmt) => match stmt.as_ref() {
            Stmt::VarDecl { name, marks, .. } => return declared(name, marks.term),
            Stmt::BindGroup(group) => match &group[..] {
                [Stmt::VarDecl { name, marks, .. }] => return declared(name, marks.term),
                _ => return None,
            },
            _ => return None,
        },
        _ => return None,
    };
    declared(name, TermMark::No)
}

/// The scalar that the bind `operand` leaves bound: `v` for `($v := $y)` and
/// `(my $v := $y)`; `None` for any other expression.
// Cost: O(l), l = the length of the name.
pub(super) fn bound_scalar(operand: &Expr) -> Option<Expr> {
    match operand.peel_parens() {
        Expr::AssignExpr { is_bind: true, .. } => stored_scalar(operand),
        Expr::DoStmt(stmt) if matches!(&**stmt, Stmt::BindGroup(_)) => stored_scalar(operand),
        _ => None,
    }
}

/// The read of the scalar or term that a declaration of `name` makes.
// Cost: O(l), l = the length of the name.
fn declared(name: &str, term: TermMark) -> Option<Expr> {
    if term != TermMark::No {
        let bare = crate::term_names::term_spelling(name).unwrap_or(name);
        return Some(Expr::BareWord(bare.to_string()));
    }
    (!name.starts_with(['@', '%', '&', '\\'])).then(|| Expr::Var(name.to_string()))
}

/// `X.AT-POS(i)` / `X.AT-KEY(k)` spelled as the subscript that calls it.
// Cost: O(n), n = AST nodes of the operand.
fn called_subscript(operand: &Expr) -> Option<Expr> {
    let Expr::MethodCall {
        target,
        name,
        args,
        modifier: None,
        quoted: false,
        ..
    } = operand.peel_parens()
    else {
        return None;
    };
    let is_positional = *name == crate::sym!("AT-POS");
    let [index] = &args[..] else { return None };
    (is_positional || *name == crate::sym!("AT-KEY")).then(|| Expr::Index {
        target: target.clone(),
        index: Box::new(index.clone()),
        is_positional,
        spelling: Default::default(),
    })
}

impl Compiler {
    /// Whether `operand` is a subscript, whose container is an element's.
    // Cost: O(1).
    fn is_element(operand: &Expr) -> bool {
        matches!(
            operand.peel_parens(),
            Expr::Index { .. } | Expr::MultiDimIndex { .. }
        )
    }

    /// Whether [`Self::compile_identity_variable`] can compile `operand`.
    // Cost: O(l), l = the length of the name.
    fn is_identity_variable(&self, operand: &Expr) -> bool {
        match operand.peel_parens() {
            Expr::Var(_) => self.container_eq_decont_name(operand).is_some(),
            Expr::BareWord(name) => self.names_sigilless_binding(name),
            _ => self.container_eq_var_slot(operand).is_some(),
        }
    }

    /// Push what the variable `operand` holds or is bound to, with its
    /// container kept.
    // Cost: O(l), l = the length of the name.
    fn compile_identity_variable(&mut self, operand: &Expr) {
        // A term may denote a bare value, which `WrapVarRef` tells apart.
        if !matches!(operand.peel_parens(), Expr::BareWord(_))
            && let Some(slot) = self.container_eq_var_slot(operand)
        {
            self.code.emit(OpCode::GetLocalRaw(slot));
            // The slot of `$!x` may hold the plain value the method started
            // with; the container is the object's (#25626).
            if let Expr::Var(name) = operand.peel_parens()
                && let Some(attr) = name.strip_prefix('!').filter(|attr| !attr.is_empty())
            {
                let name_idx = self.code.add_constant(Value::str(attr.to_string()));
                self.code.emit(OpCode::AttrContainerRef(name_idx));
            }
            return;
        }
        self.compile_expr(operand);
        // A variable of an enclosing scope: its cell.
        if !self.emit_outer_entry_cell()
            && let Some(name) = self.container_eq_decont_name(operand)
        {
            self.emit_wrap_var_ref(&name);
            self.code.emit(OpCode::CaptureRwArgCell);
        }
    }

    /// Push whether `left` and `right` are the same container or object, as
    /// a Bool.
    // Cost: O(1) at compile time per operand shape; the emitted opcode's cost
    // is stated on its dispatch arm.
    pub(super) fn compile_container_identity(&mut self, left: &Expr, right: &Expr) {
        // `(my $e := @b[1]) =:= @b[1]`: store first, then ask about the variable,
        // which knows its container; the value of the expression does not.
        // The right one is stored first only if nothing on the left can tell.
        let (stored_left, stored_right) = (stored_scalar(left), stored_scalar(right));
        let stored_right = stored_right.filter(|_| {
            stored_left.is_some()
                || Self::xx_lhs_is_pure_value(left)
                || matches!(left.peel_parens(), Expr::Index { target, index, .. }
                    if Self::xx_lhs_is_pure_value(target) && Self::xx_lhs_is_pure_value(index))
        });
        for (operand, stored) in [(left, &stored_left), (right, &stored_right)] {
            if stored.is_some() {
                self.compile_expr(operand);
                self.code.emit(OpCode::Pop);
            }
        }
        let left = stored_left.as_ref().unwrap_or(left);
        let right = stored_right.as_ref().unwrap_or(right);
        // `CORE::<&uc>` is the routine `&CORE::uc` is.
        let (left_routine, right_routine) = (setting_routine(left), setting_routine(right));
        let left = left_routine.as_ref().unwrap_or(left);
        let right = right_routine.as_ref().unwrap_or(right);
        // `LEXICAL::<$x>` is the `$x` a scope around here declares.
        let left_lexical = self.declared_lexical_variable(left);
        let right_lexical = self.declared_lexical_variable(right);
        let left = left_lexical.as_ref().unwrap_or(left);
        let right = right_lexical.as_ref().unwrap_or(right);
        // `(@a[$i++] = 5) =:= $x` compares the element.
        let left_element = self.assigned_element_source(left);
        let right_element = self.assigned_element_source(right);
        let left = left_element.as_ref().unwrap_or(left);
        let right = right_element.as_ref().unwrap_or(right);
        // Both stores have already run. Compare the selected value or
        // element with the other operand, preserving element identity.
        if left_element.is_some()
            && self.compile_container_choice(left, |c, arm| {
                if right_element.is_none()
                    || !c.compile_container_choice(right, |c, other| {
                        c.compare_identity_operands(arm, other);
                    })
                {
                    c.compare_identity_operands(arm, right);
                }
            })
            || right_element.is_some()
                && self.compile_container_choice(right, |c, arm| {
                    c.compare_identity_operands(left, arm);
                })
        {
            return;
        }
        self.compare_identity_operands(left, right);
    }

    // Cost: O(1) per operand shape besides compiling the operands.
    fn compare_identity_operands(&mut self, left: &Expr, right: &Expr) {
        // Against a bare value the call answers what it answers: a user's or a
        // buffer's `AT-POS` may hand back the value itself.
        let call_of = |operand: &Expr, other: &Expr| {
            called_subscript(operand).filter(|_| !self.expr_is_decontainerized_value(other))
        };
        let (left_call, right_call) = (call_of(left, right), call_of(right, left));
        let left = left_call.as_ref().unwrap_or(left);
        let right = right_call.as_ref().unwrap_or(right);
        // A literal `Nil` operand (`$x =:= Nil`, `@list[$i] =:= Nil`):
        // Nil is a singleton, never a container, so this is a pure value
        // identity check — a read that yields literal Nil (e.g. a `.List`
        // hole element) IS Nil. Emit with no fresh-container flags so the
        // VM falls through to object identity. Two *reads* that both
        // happen to yield Nil stay non-identical via the fresh flags below.
        let left_lit_nil = matches!(left, Expr::Literal(lit) if lit.is_nil());
        let right_lit_nil = matches!(right, Expr::Literal(lit) if lit.is_nil());
        if left_lit_nil || right_lit_nil {
            self.compile_expr(left);
            self.compile_expr(right);
            self.code.emit(OpCode::ContainerEq(0));
            return;
        }
        // A typed readonly parameter (`Int $x`) is bound straight to the
        // argument, so against a bare value (a literal or type object) or
        // another such parameter `=:=` is value identity (#16959).
        let direct = |e: &Expr| matches!(e.peel_parens(), Expr::Var(n) if self.direct_bound_params.contains(n));
        let bare_value = |e: &Expr| matches!(e.peel_parens(), Expr::Literal(_) | Expr::BareWord(_));
        if (direct(left) && (bare_value(right) || direct(right)))
            || (direct(right) && bare_value(left))
        {
            self.compile_expr(left);
            self.compile_expr(right);
            self.code.emit(OpCode::ContainerEq(0));
            return;
        }
        // `EXPR.self` hands back the invocant's *value*, never its
        // container, so pairing it with a named variable is decided by
        // whether that name has a container at all — a runtime fact (`:=`
        // vs `=`), so it goes to `ContainerEqDeconted` rather than being
        // folded here. Checked before the both-named case below, which a
        // method call can never satisfy anyway.
        //
        // A literal or a type-object / term bareword (`$x =:= 1`,
        // `$x =:= IterationEnd`) is a bare value in the same way: it is
        // the same "container" as `$x` only when `$x` was `:=`-bound to it
        // and so owns no Scalar (`my $x = 1; $x =:= 1` is False).
        // An `@`/`%` variable is the Array/Hash itself, never a Scalar, so
        // against a `$` variable it decides the same way: `$x =:= @a` only
        // when `$x` is `:=`-bound to it (`my $w = @a` owns a Scalar).
        let is_aggregate_var = |e: &Expr| matches!(e, Expr::ArrayVar(_) | Expr::HashVar(_));
        let names_scalar = |e: &Expr| match e.peel_parens() {
            Expr::Var(_) => true,
            Expr::BareWord(name) => self.names_sigilless_binding(name),
            _ => false,
        };
        let self_decont_name = if self.expr_is_decontainerized_value(left)
            || (is_aggregate_var(left) && names_scalar(right))
        {
            self.container_eq_decont_name(right)
        } else if self.expr_is_decontainerized_value(right)
            || (is_aggregate_var(right) && names_scalar(left))
        {
            self.container_eq_decont_name(left)
        } else {
            None
        };
        if let Some(name) = self_decont_name {
            if name == "_"
                && let Some(&slot) = self.local_map.get("_")
                && self.readonly_topic_slot == Some(slot)
                && self.code.local_sym(slot as usize) == Some(crate::symbol::wk::given_topic())
            {
                // A value topic in a hidden slot has no name-based binding
                // record. Read the raw slot so any cell it carries still stays
                // distinct from a bare value such as IterationEnd.
                for operand in [left, right] {
                    if matches!(operand.peel_parens(), Expr::Var(n) if n == "_") {
                        self.code.emit(OpCode::GetLocalRaw(slot));
                    } else {
                        self.compile_expr(operand);
                    }
                }
                self.code.emit(OpCode::ContainerEq(4));
                return;
            }
            self.compile_expr(left);
            self.compile_expr(right);
            let name_idx = self.variable_name_constant(&name);
            self.code.emit(OpCode::ContainerEqDeconted { name_idx });
            return;
        }
        // Resolve variable names from both sides, including through
        // list-indexing patterns like ($foo, "x")[0] which preserves
        // the container of $foo.
        // A sigilless parameter (`\p`) binds to the caller's container, and
        // the binder records which variable it aliases: it is a named
        // operand like a `$` variable, not a bare value.
        let sigilless_name = |e: &Expr| match e.peel_parens() {
            Expr::BareWord(n) if self.sigilless_locals.contains(n) => {
                self.container_eq_decont_name(e)
            }
            _ => None,
        };
        let name_of = |e: &Expr| {
            Self::resolve_container_var_name(e)
                .or_else(|| sigilless_name(e))
                .or_else(|| self.code_variable_key(e))
        };
        let (left_name, right_name) = (name_of(left), name_of(right));
        if let (Some(ln), Some(rn)) = (&left_name, &right_name) {
            self.compile_expr(left);
            self.compile_expr(right);
            let left_idx = self.variable_name_constant(ln);
            let right_idx = self.variable_name_constant(rn);
            let slot_of = |name: &str| {
                self.local_map
                    .get(name)
                    .copied()
                    .unwrap_or(crate::opcode::NO_LOCAL_SLOT)
            };
            let (left_slot, right_slot) = (slot_of(ln), slot_of(rn));
            self.code.emit(OpCode::ContainerEqNamed {
                left_name_idx: left_idx,
                right_name_idx: right_idx,
                left_slot,
                right_slot,
            });
            return;
        }
        // Mixed case: one side is a variable, the other an element: the raw
        // variable against the element's container.
        // An element of an `@`/`%` variable is a Scalar container, so
        // against an `@`/`%` variable only a shared bound cell makes the
        // two identical. An element of a List (`$cap[1]` for
        // `$cap = (0, @a)`) is the value itself and keeps the value
        // comparison.
        let raw_eq_op = |var: &Expr, index: &Expr| {
            let aggregate_elem = matches!(
                index,
                Expr::Index { target, .. }
                    if matches!(target.as_ref(), Expr::ArrayVar(_) | Expr::HashVar(_))
            );
            if aggregate_elem && matches!(var, Expr::ArrayVar(_) | Expr::HashVar(_)) {
                OpCode::ContainerEqRawAggregate
            } else {
                OpCode::ContainerEqRaw
            }
        };
        let decidable = |e: &Expr| Self::is_element(e) || self.is_identity_variable(e);
        if (Self::is_element(left) || Self::is_element(right))
            && decidable(left)
            && decidable(right)
        {
            let op = if Self::is_element(left) {
                raw_eq_op(right, left)
            } else {
                raw_eq_op(left, right)
            };
            for operand in [left, right] {
                if Self::is_element(operand) {
                    self.compile_index_element(operand.peel_parens());
                } else {
                    self.compile_identity_variable(operand);
                }
            }
            self.code.emit(op);
            return;
        }
        let left_fresh = Self::is_element(left);
        let right_fresh = Self::is_element(right);
        let mut flags =
            (if left_fresh { 1u8 } else { 0u8 }) | (if right_fresh { 2u8 } else { 0u8 });
        // Any other operand against an element: a subscript can denote either a
        // Scalar or a value bound directly to a slot, which the comparison
        // tells apart.
        if left_fresh != right_fresh {
            for (operand, indexed) in [(left, left_fresh), (right, right_fresh)] {
                if indexed {
                    self.compile_index_element(operand.peel_parens());
                } else {
                    self.compile_expr(operand);
                }
            }
            self.code.emit(OpCode::ContainerEq(flags | 8));
            return;
        }
        // `f($a) =:= $b` / `f($a) =:= g($b)` for a Block `f` returning its
        // tail's container: compare the cells, so a scalar variable
        // operand is captured as its cell and a call result is kept raw.
        let is_call = |e: &Expr| matches!(e.peel_parens(), Expr::Call { .. } | Expr::CallOn { .. });
        let cell_var = |c: &Self, e: &Expr| match e.peel_parens() {
            Expr::Var(n)
                if c.local_map.contains_key(n.as_str()) && Self::is_plain_lexical_name(n) =>
            {
                Some(n.clone())
            }
            _ => None,
        };
        let (lv, rv) = (cell_var(self, left), cell_var(self, right));
        if (is_call(left) && (is_call(right) || rv.is_some())) || (is_call(right) && lv.is_some()) {
            flags |= 4;
            for (e, v) in [(left, &lv), (right, &rv)] {
                self.compile_expr(e);
                if let Some(n) = v {
                    self.emit_wrap_var_ref(n);
                    self.code.emit(OpCode::CaptureVarCell);
                }
            }
            self.code.emit(OpCode::ContainerEq(flags));
            return;
        }
        self.compile_expr(left);
        self.compile_expr(right);
        self.code.emit(OpCode::ContainerEq(flags));
    }
}
