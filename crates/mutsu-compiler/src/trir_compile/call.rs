//! Compiling a call inside a TRIR body — ADR-0110 §3.3.
//!
//! Two shapes, and which one a call gets is decided entirely by what the
//! compiler can prove about the callee:
//!
//! - **Resolved** (`CallTr`): the callee is a routine this same compile has
//!   already registered with a chunk of its own, so its signature is known
//!   here. The binder is compiled away and a native `is rw` parameter is
//!   passed as a reference to the caller's slot.
//! - **Generic** (`CallGen`): anything else — a forward reference (JSON::Fast's
//!   `nom-ws` calls `nom-comment`, declared eleven lines later), a routine in
//!   another compunit, a builtin, or a cold `die` helper whose body is
//!   arbitrary Raku. The arguments are boxed and the ordinary dispatch takes
//!   it.
//!
//! The generic form is what keeps eligibility from collapsing: every one of
//! `JSON::Fast`'s scanner routines ends in an error helper, and refusing the
//! routine for its cold path would leave the hot loop untyped too.

use super::{Binding, TrirCompiler};
use crate::ast::{Expr, Stmt};
use crate::symbol::Symbol;
use crate::token_kind::TokenKind;
use crate::trir_ir::{TrArg, TrCallee, TrInnerCall, TrKind, TrLink, TrOp};

impl TrirCompiler<'_> {
    /// Whether calling `name`, with or without an argument list, declines the
    /// routine: `nextsame` / `nextwith` do not come back, the next candidate's
    /// value unwinds as this routine's own return, which the VM's call frame
    /// catches and a TRIR frame does not.
    // Cost: O(1).
    pub(super) fn declines_returning_redispatch(&mut self, name: &str) -> bool {
        let declines = matches!(name, "nextsame" | "nextwith");
        if declines {
            self.note_decline(|| format!("{name} returns from the calling frame"));
        }
        declines
    }

    /// Compile `name(args)`, answering the kind it leaves on a bank.
    pub(super) fn compile_routine_call(&mut self, name: &str, args: &[Expr]) -> Option<TrKind> {
        if args.len() > u8::MAX as usize || args.iter().any(Self::is_named_arg) {
            self.note_decline(|| format!("call to {name} with a named or spread argument"));
            return None;
        }
        // An atomic names its target variable, and works on the variable itself
        // (a shared cell, an attribute, the name-keyed lane): a frame slot of
        // this chunk is none of those, and a call by name sees only the value.
        // The integer atomics also refuse a target that is not a native-integer
        // container, which the VM's lowering decides (#11834). Leave the
        // routine to the VM.
        if name.starts_with("__mutsu_atomic_")
            || name.starts_with("__mutsu_cas_")
            || name.starts_with("atomic-")
            || name.contains('⚛')
            || name == "cas"
        {
            self.note_decline(|| format!("the atomic {name} addresses its target by name"));
            return None;
        }
        // `EVAL` compiles its snippet against the calling frame: its
        // undeclared-variable check reads the frame's `CompiledCode`
        // (`eval_scopes`, #10511), which a TRIR frame does not install.
        // Leave the routine to the VM, for `EVAL($code) = 5` as well.
        let assigned = match crate::lvalue_call::classify(name, args) {
            Some(crate::lvalue_call::LvalueCall::AssignNamedSub(call)) => Some(call.routine),
            Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) => Some(call.method),
            _ => None,
        };
        if matches!(name, "EVAL" | "EVALFILE")
            || matches!(assigned, Some(Expr::Literal(routine)) if routine.as_str() == Some("EVAL"))
        {
            self.note_decline(|| format!("{name} compiles against the calling frame"));
            return None;
        }
        // `undefine` and `VAR` are compiled by name against the container of
        // their operand; the routine called here would get its value (#25198).
        if matches!(name, "undefine" | "VAR") {
            self.note_decline(|| format!("{name} works on its operand's container"));
            return None;
        }
        // `abs` of a native integer is `abs_i`, which wraps: `native_abs_call`
        // of the VM's compiler. The routine called here would get an `Int`.
        if name == "abs"
            && let [Expr::Var(operand)] = args
            && self
                .binding_of(operand)
                .is_some_and(|binding| binding.kind == TrKind::Int)
        {
            self.note_decline(|| "abs of a native integer".to_string());
            return None;
        }
        if self.declines_returning_redispatch(name) {
            return None;
        }
        // `$p.m(...) = v` on a read-only parameter: whether that is legal
        // depends on the method (`.substr-rw` needs the parameter's own
        // container and must die; an `is rw` accessor writes the object and
        // must not), and the builtin decides it from the parameter's readonly
        // mark, which only the VM's binder records. Leave the routine to the
        // VM, as a plain assignment to a read-only parameter already is (#10893).
        if let Some(crate::lvalue_call::LvalueCall::AssignMethod(call)) =
            crate::lvalue_call::classify(name, args)
            && let Expr::Var(n) = call.invocant
            && let Some(Binding { slot, kind }) = self.binding_of(n)
            && self.slot_is_readonly_param(slot, kind)
        {
            self.note_decline(|| format!("method lvalue on the read-only parameter {n}"));
            return None;
        }
        // `substr-rw($s, 0, 1) = v`, `f($s) = v`, `undefine($s) = v`: the call
        // on the left writes through the variable it is handed, which here
        // would be a copy of its value.
        if crate::lvalue_call::assigned_call_args(name, args)
            .is_some_and(|args| args.iter().any(|arg| self.may_answer_a_variable(arg)))
            || self.assigns_view_of_variable(name, args)
        {
            self.note_decline(|| format!("{name} writes through a variable of the frame"));
            return None;
        }
        // `($a, $b) = LIST`: which target takes what is worked out by the
        // compiler of the VM (`list_assign_slices`). The builtin would be
        // handed the values of the targets, not the variables.
        if let Some(crate::lvalue_call::LvalueCall::AssignCallable(call)) =
            crate::lvalue_call::classify(name, args)
            && matches!(call.callable, Expr::ArrayLiteral(_))
        {
            self.note_decline(|| "a list assignment".to_string());
            return None;
        }
        let operands: Vec<&Expr> = args.iter().collect();
        if crate::compiler::late_writes::has_late_write(&operands) {
            self.note_decline(|| format!("an argument of {name} writes an earlier one"));
            return None;
        }
        let callee = self.resolve_trir_callee(name, args.len());
        let params = callee.as_ref().map(|link| link.chunk.params.clone());
        let mut plan = Vec::with_capacity(args.len());
        for (i, a) in args.iter().enumerate() {
            // A parameter the callee declares `is rw` takes the variable, not
            // its value. With no resolved signature the callee MIGHT have
            // one, so a named variable is passed as a container either way
            // and read back after the call.
            let wants_ref = match &params {
                Some(ps) => ps.get(i).map(|p| p.is_rw).unwrap_or(false),
                None => true,
            };
            let want_kind = params.as_deref().and_then(|p| p.get(i).map(|p| p.kind));
            // `f($c ?? $x !! 3)`: an `is rw` parameter binds the variable the
            // conditional picks, which a value on this chunk's stack is not.
            // A core routine binds none.
            if callee.is_none()
                && !mutsu_syntax::core_routine_names::is_core_routine(name)
                && self.may_pick_variable(a)
            {
                self.note_decline(|| format!("a conditional over variables passed to {name}"));
                return None;
            }
            match self.compile_call_arg(a, wants_ref, want_kind) {
                Some(arg) => plan.push(arg),
                None => {
                    self.note_decline(|| format!("argument {} of the call to {name}", i + 1));
                    return None;
                }
            }
        }
        // ADR-8673 D2: a small linked callee is spliced in, not called.
        if let Some(link) = &callee
            && self
                .try_inline_call(link, crate::symbol::Symbol::intern(name), &plan)
                .is_some()
        {
            return Some(TrKind::Obj);
        }
        let (kind, site_callee, sym) = match callee {
            Some(link) => (
                TrKind::Obj,
                TrCallee::Trir(link),
                crate::symbol::Symbol::intern(name),
            ),
            None => (
                TrKind::Obj,
                TrCallee::Generic,
                crate::symbol::Symbol::intern(name),
            ),
        };
        let idx = self.calls.len() as u32;
        let resolved = matches!(site_callee, TrCallee::Trir { .. });
        let mask_width = crate::opcode::LITERAL_MASK_SHIFT as usize;
        let native_args = plan
            .iter()
            .enumerate()
            .take(mask_width)
            .fold(0, |mask, (i, arg)| {
                let native = match arg {
                    TrArg::Native(..) | TrArg::Ref(..) => true,
                    TrArg::Obj(slot) => self.native_str_slots.contains(slot),
                    _ => false,
                };
                mask | (u32::from(native) << i)
            });
        // As `Compiler::literal_native_args_mask`, which leaves these three out.
        let native_args = if matches!(name, "floor" | "ceiling" | "ceil") {
            native_args
        } else {
            native_args | written_literals(args)
        };
        self.calls.push(TrInnerCall {
            callee: site_callee,
            name: sym,
            args: plan,
            arg_names: passed_names(args),
            native_args,
            result: kind,
            line: self.cur_line,
            forward: Default::default(),
        });
        self.ops.push(if resolved {
            TrOp::CallTr(idx)
        } else {
            TrOp::CallGen(idx)
        });
        Some(kind)
    }

    /// Whether `name(args)` is `$s.substr-rw(...) = v` or
    /// `undefine($s) = v`, whose left side is a view of `$s` itself.
    // Cost: O(n), n = size of the left side.
    fn assigns_view_of_variable(&self, name: &str, args: &[Expr]) -> bool {
        use crate::lvalue_call::LvalueCall;
        match crate::lvalue_call::classify(name, args) {
            Some(LvalueCall::AssignMethod(call)) => {
                matches!(call.method, Expr::Literal(method)
                    if method.as_str().is_some_and(super::sigilless_local::answers_argument_container))
                    && self.may_answer_a_variable(call.invocant)
            }
            Some(LvalueCall::AssignCallable(call)) => match call.callable.peel_parens() {
                Expr::Call { args, .. } | Expr::UserRoutineCall { args, .. } => {
                    args.iter().any(|arg| self.may_answer_a_variable(arg))
                }
                _ => false,
            },
            _ => false,
        }
    }

    /// One argument's supply plan.
    ///
    /// `wants_ref` is whether the callee might WRITE this argument. When it
    /// is set and the argument names one of this frame's own variables, the
    /// variable itself is passed; otherwise the argument is evaluated to a
    /// value like any other.
    fn compile_call_arg(
        &mut self,
        a: &Expr,
        wants_ref: bool,
        want_kind: Option<TrKind>,
    ) -> Option<TrArg> {
        if wants_ref {
            // A slot whose reads rely on it never being written, or whose
            // stores must wrap, cannot be handed to a callee that might
            // write it.
            let lvalue = match a {
                Expr::Var(n) => Some(n.as_str()),
                Expr::Unary { expr, .. } => match expr.as_ref() {
                    Expr::Var(n) => Some(n.as_str()),
                    _ => None,
                },
                Expr::AssignExpr { name, .. } => Some(name.as_str()),
                _ => None,
            };
            let fixed = lvalue.and_then(|n| {
                let Binding { slot, kind } = self.binding_of(n)?;
                Some((
                    n.to_string(),
                    self.slot_is_sized(slot, kind),
                    self.slot_is_bound(slot, kind),
                ))
            });
            match fixed {
                Some((n, true, _)) => {
                    self.note_decline(|| format!("sized {n} passed where a callee might write it"));
                    return None;
                }
                // A `:=`-bound value is not a container, so it goes over as
                // the value, exactly as the binding itself would: a callee
                // that writes an `is rw` parameter bound to it dies on the
                // untyped path too. A resolved `is rw` parameter needs a
                // slot reference, which a value is not.
                Some((n, _, true)) => {
                    if want_kind.is_some() {
                        self.note_decline(|| format!("the `:=`-bound {n} passed `is rw`"));
                        return None;
                    }
                }
                // A readonly parameter of this routine is a value, not a
                // container: a resolved callee's `is rw` parameter would get
                // a reference to its slot, so decline and let the untyped
                // call refuse it (#13782). A generic callee gets the slot,
                // which `exec_trir_generic_call` hands over as a value.
                _ if want_kind.is_some()
                    && matches!(a, Expr::Var(n) if self.is_readonly_param(n)) =>
                {
                    self.note_decline(|| "a readonly parameter passed `is rw`".to_string());
                    return None;
                }
                _ => {
                    // `f($pos)` — the variable itself.
                    if let Expr::Var(n) = a
                        && let Some(arg) = self.slot_arg(n)
                    {
                        return Some(arg);
                    }
                    // `f($free)` to a generic callee — a free variable,
                    // handed over as itself so an `is rw` parameter can
                    // bind the variable's own cell (#10372). A resolved
                    // callee's `is rw` parameter needs a slot reference,
                    // which a free variable is not, so that declines below.
                    if want_kind.is_none()
                        && let Expr::Var(n) = a
                        && self.binding_of(n).is_none()
                        && Self::is_plain_outer_name(n)
                        && !matches!(n.as_str(), "_" | "/" | "¢")
                    {
                        return Some(TrArg::Outer(self.outer(n)));
                    }
                }
            }
            // `f(++$pos)` — Raku's `++` yields the container, so this binds
            // the variable too. Emit the increment, then pass the variable.
            if let Expr::Unary { op, expr, .. } = a
                && matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus)
                && let Expr::Var(n) = expr.as_ref()
                && let Some(arg) = self.slot_arg(n)
            {
                self.compile_unary_sink(op, n)?;
                return Some(arg);
            }
            // `f(my $pos = EXPR)` — the declaration's value is the new
            // variable, so it binds like `f($pos)` once declared (BSON::Simple's
            // `bson-decode($bson, my $pos = 0)` into an `is rw` parameter).
            if let Expr::DoStmt(stmt) = a
                && let Stmt::VarDecl { name, .. } = stmt.as_ref()
                && !name.starts_with(['@', '%', '&'])
            {
                self.compile_var_decl(stmt, false)?;
                if let Some(arg) = self.slot_arg(name) {
                    return Some(arg);
                }
                self.note_decline(|| format!("the declared {name} passed by variable"));
                return None;
            }
            // `f($pos = EXPR)` — same, after the assignment.
            if let Expr::AssignExpr {
                name,
                expr,
                is_bind: false,
            } = a
                && let Some(arg) = self.slot_arg(name)
            {
                let Binding { slot, kind } = self.binding_of(name)?;
                self.check_not_bound(slot, kind, name)?;
                let got = self.compile_expr_for(expr, kind)?;
                let tn = self.native_type_name(slot);
                self.coerce_store(got, kind, tn)?;
                if kind == TrKind::Obj && !name.starts_with(['@', '%']) {
                    self.itemize_assigned(got, expr);
                }
                self.store(slot, kind);
                return Some(arg);
            }
            // Not an lvalue this frame owns. A resolved callee's `is rw`
            // parameter cannot bind a temporary, so decline; a generic
            // callee's might not be `is rw` at all, so a value is right.
            if want_kind.is_some() {
                return None;
            }
        }
        let got = self.compile_expr(a)?;
        let kind = match want_kind {
            Some(k) => {
                self.coerce(got, k)?;
                k
            }
            // A generic callee takes everything boxed.
            None => {
                self.coerce(got, TrKind::Obj)?;
                TrKind::Obj
            }
        };
        Some(TrArg::Value(kind))
    }

    /// Whether `arg` is a conditional an arm of which is a variable that is no
    /// readonly parameter.
    // Cost: O(a * p), a = arms of the conditional, p = parameters.
    fn may_pick_variable(&self, arg: &Expr) -> bool {
        let mut picks = false;
        let mut pending = vec![arg.peel_parens()];
        while let Some(expr) = pending.pop() {
            match expr {
                Expr::Ternary {
                    then_expr,
                    else_expr,
                    ..
                } => pending.extend([then_expr.peel_parens(), else_expr.peel_parens()]),
                Expr::Binary {
                    left, op, right, ..
                } if op.is_short_circuit_choice() => {
                    pending.extend([left.peel_parens(), right.peel_parens()]);
                }
                Expr::Var(name) => picks |= !self.is_readonly_param(name),
                _ => {}
            }
        }
        picks && !matches!(arg.peel_parens(), Expr::Var(_))
    }

    /// The by-variable argument form for a name this frame owns, or `None`.
    fn slot_arg(&self, name: &str) -> Option<TrArg> {
        let Binding { slot, kind } = self.binding_of(name)?;
        Some(match kind {
            _ if self.is_rw_param_slot(slot, kind) => TrArg::Ref(slot, kind),
            TrKind::Int | TrKind::Num => TrArg::Native(slot, kind),
            TrKind::Obj => TrArg::Obj(slot),
        })
    }

    /// Whether `name` still binds one of this routine's own parameters that
    /// is not `is rw` (the only trait TRIR admits), i.e. a readonly one.
    // Cost: O(p), p = parameters.
    fn is_readonly_param(&self, name: &str) -> bool {
        self.binding_of(name)
            .is_some_and(|Binding { slot, kind }| self.slot_is_readonly_param(slot, kind))
    }

    /// Whether `slot` is one of this routine's own native `is rw` parameters,
    /// i.e. already holds a reference rather than a value.
    fn is_rw_param_slot(&self, slot: u16, kind: TrKind) -> bool {
        kind.is_native()
            && self
                .params
                .iter()
                .any(|p| p.is_rw && p.slot == slot && p.kind.is_native())
    }

    /// The link to the callee when this compile has already registered it
    /// with a chunk.
    fn resolve_trir_callee(&self, name: &str, arity: usize) -> Option<TrLink> {
        let (key, fingerprint) = *self.routines?.get(&(name.to_string(), arity))?;
        let cf = self.fns?.get(&key)?;
        if cf.fingerprint != fingerprint {
            return None;
        }
        let link = TrLink::to(key, cf)?;
        // A `CallTr` binds by copying, with no type test; a callee whose
        // parameters carry a nominal check goes through `CallGen`, whose
        // run-time link binds through `bind_ro_param`.
        if link
            .chunk
            .params
            .iter()
            .any(|p| p.check.is_some() || p.sigilless)
        {
            return None;
        }
        (link.chunk.params.len() == arity).then_some(link)
    }

    /// True for a named argument (`key => v`) or a `|EXPR` spread, neither
    /// of which any TRIR call shape supplies. Mirrors
    /// `Compiler::is_named_arg_expr`.
    fn is_named_arg(e: &Expr) -> bool {
        match e {
            Expr::Binary { op, .. } => *op == TokenKind::FatArrow,
            Expr::Unary { op, .. } => *op == TokenKind::Pipe,
            Expr::Literal(lit) => matches!(lit.view(), crate::ast::LitView::Pair(_)),
            _ => false,
        }
    }
}

/// The scalar variables among `args`, by position.
// Cost: O(a), a = arguments.
fn passed_names(args: &[Expr]) -> Box<[(u8, Symbol)]> {
    let named = |(i, arg): (usize, &Expr)| match arg {
        Expr::Var(name) => Some((u8::try_from(i).ok()?, Symbol::intern(name))),
        _ => None,
    };
    args.iter().enumerate().filter_map(named).collect()
}

/// The positions of `args` written as a number or a string, in the upper half
/// of a call site's native mask.
// Cost: O(a), a = arguments.
fn written_literals(args: &[Expr]) -> u32 {
    let is_literal = |arg: &Expr| {
        let written = match arg {
            Expr::Unary {
                op: TokenKind::Minus,
                expr,
                ..
            } => expr,
            _ => arg,
        };
        matches!(written, Expr::Literal(value) if matches!(
            value.view(),
            crate::ast::LitView::Int(_) | crate::ast::LitView::Num(_) | crate::ast::LitView::Str(_)
        ))
    };
    args.iter()
        .take(crate::opcode::LITERAL_MASK_SHIFT as usize)
        .enumerate()
        .filter(|(_, arg)| is_literal(arg))
        .fold(0, |mask, (i, _)| {
            mask | 1 << (i as u32 + crate::opcode::LITERAL_MASK_SHIFT)
        })
}
