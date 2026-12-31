//! Expression lowering for [`super::TrirCompiler`].
//!
//! Every arm either proves its operand kinds and emits typed ops, or returns
//! `None` and declines the whole routine. Type inference is deliberately
//! trivial (ADR-0110 §3.2): slot kinds, literal kinds, and typed-op result
//! kinds. No flow-sensitive inference, no speculation.

use super::{Binding, TrirCompiler};
use crate::ast::{Expr, Stmt};
use crate::token_kind::TokenKind;
use crate::trir_ir::{TrKind, TrOp};
use crate::value::LiteralValueExt;
use crate::value::{Value, ValueView};

impl TrirCompiler<'_> {
    /// Compile `e` for its value, answering the bank/kind it left it on.
    // ast-walkers: allow -- code generation: emits ops while it descends, it asks no question
    pub(super) fn compile_expr(&mut self, e: &Expr) -> Option<TrKind> {
        self.nqp_sourced = false;
        self.nqp_int_result = false;
        match e {
            // Transparent, exactly as the untyped compiler treats it: the
            // marker exists for the junction chain-flattener, not for
            // evaluation.
            Expr::Grouped(inner) => self.compile_expr(inner),
            // `(my int $end = EXPR)` in expression position: the parser wraps
            // the declaration as a statement, and its value is the bound
            // value. JSON::Fast's scanners are written almost entirely this
            // way.
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::VarDecl { .. } => self.compile_var_decl(stmt, true)?,
                // A block run for its value — `"... {nqp::chr($o).raku} ..."`
                // in every scanner's error message. A bare block sees the
                // enclosing lexicals and its own `my`s are its own, so it is
                // its statements in a nested scope.
                Stmt::Block(stmts) => {
                    let saved = self.locals.clone();
                    let last = self.compile_body(stmts, false);
                    self.locals = saved;
                    match last? {
                        Some(kind) => Some(kind),
                        None => {
                            let idx = self.add_const(Value::NIL);
                            self.ops.push(TrOp::ConstObj(idx));
                            Some(TrKind::Obj)
                        }
                    }
                }
                _ => None,
            },
            Expr::Ternary {
                cond,
                then_expr,
                else_expr,
            } => self.compile_ternary(cond, then_expr, else_expr),
            Expr::Literal(v) => self.compile_literal(&(v.to_value())),
            // A bareword term: a type object (`Map`, `NFD`), a constant, a
            // package. It appears as an argument to `nqp::getattr`/`istype`/
            // `create` throughout JSON::Fast.
            Expr::BareWord(name) => {
                if name.starts_with("nqp::") {
                    // A no-paren zero-argument nqp term.
                    return self.compile_nqp_value_op(name, &[]);
                }
                // A sigilless local (`my \pairs := EXPR`) holds exactly what
                // was bound: its read is that value, wherever it is used.
                if let Some(Binding { slot, kind }) =
                    self.binding_of(&super::params::sigilless_local_key(name))
                {
                    self.nqp_operand = false;
                    self.load(slot, kind);
                    return Some(kind);
                }
                // A sigilless parameter (`\codes`) is read as a bareword. It
                // may be bound to the caller's CONTAINER, which a slot holding
                // its value can stand in for only where the value is all that
                // is used: as an `nqp::` op's operand. Handed on to a routine
                // (`leaf(c)`), the container itself would have to travel.
                if let Some(Binding { slot, kind }) =
                    self.binding_of(&super::params::sigilless_key(name))
                {
                    if !std::mem::take(&mut self.nqp_operand) {
                        let n = name.clone();
                        self.note_decline(|| {
                            format!("sigilless {n} used other than as an nqp:: operand")
                        });
                        return None;
                    }
                    self.sigilless_reads.push((slot, self.ops.len()));
                    self.load(slot, kind);
                    return Some(kind);
                }
                // A no-paren call to an inlined inner sub.
                if self.inline_subs.contains_key(name.as_str()) {
                    return self.compile_inline_call(name, &[]);
                }
                // A bare `nextsame` is a call, resolved by name at run time.
                if self.declines_returning_redispatch(name) {
                    return None;
                }
                let mut written = None;
                // Which invocant `self` names, and whether there is one, is
                // known when the routine runs. No other declaration of the
                // name comes before it.
                let term = self
                    .bareword_term
                    .filter(|_| crate::symbol::Symbol::intern(name) != crate::symbol::wk::self_());
                match term.map(|term| term(name)) {
                    Some(super::BarewordTerm::Known(v)) => return self.compile_known_term(&v),
                    Some(super::BarewordTerm::Binding) => {
                        let n = name.clone();
                        self.note_decline(|| format!("enclosing term {n}"));
                        return None;
                    }
                    Some(super::BarewordTerm::Written(registered)) => written = Some(registered),
                    Some(super::BarewordTerm::ByName) | None => {}
                }
                let site = crate::opcode_sites::ClassOperandSite::term(
                    crate::symbol::Symbol::intern(name),
                )
                .in_scope(self.class_operand_scope())
                .naming(written);
                self.ops.push(TrOp::ClassOperand(Box::new(site)));
                Some(TrKind::Obj)
            }
            Expr::Var(name) => self.compile_var(name),
            // `%result` / `@result`: the same slot the declaration made,
            // keyed by the sigiled name.
            Expr::ArrayLiteral(items) => {
                if items.len() > u16::MAX as usize {
                    return None;
                }
                for it in items {
                    let k = self.compile_expr(it)?;
                    self.coerce(k, TrKind::Obj)?;
                }
                self.ops.push(TrOp::MakeListN(items.len() as u16));
                Some(TrKind::Obj)
            }
            Expr::HashVar(n) => self.compile_sigiled_var('%', n),
            Expr::ArrayVar(n) => self.compile_sigiled_var('@', n),
            // `"at $pos: ..."` — the pieces, concatenated. Every `die` helper
            // in a hand-written scanner is one of these, and refusing them
            // would refuse the routine that raises the error.
            Expr::StringInterpolation(parts) => {
                if parts.len() > u16::MAX as usize {
                    return None;
                }
                for p in parts {
                    let k = self.compile_expr(p)?;
                    self.coerce(k, TrKind::Obj)?;
                }
                self.ops.push(TrOp::ConcatN(parts.len() as u16));
                Some(TrKind::Obj)
            }
            _ if super::truth::is_truth_expr(e) => self.compile_bool(e),
            Expr::Unary { op, expr, .. } => self.compile_unary(op, expr, false),
            Expr::PostfixOp { op, expr }
                if matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus) =>
            {
                self.compile_postfix_step(op, expr)
            }
            Expr::Binary {
                left, op, right, ..
            } => self.compile_binary(left, op, right),
            Expr::Call { name, args, .. } => self.compile_call(name.as_str(), args),
            Expr::LvalueCall { form, args } => self.compile_call(form.name(), args),
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                quoted: false,
                ..
            } => self.compile_method_call(target, name.as_str(), args),
            // `.^name`: the general method dispatch's `^name`, which is what
            // the VM's `CallMethod` with a `^` modifier calls once its
            // plain-value lane does not apply (`rewrite_method_name`).
            Expr::MethodCall {
                target,
                name,
                args,
                modifier: Some('^'),
                quoted: false,
                ..
            } => self.compile_method_call(target, &format!("^{}", name.resolve()), args),
            // ADR-20992 B.6: `$sorted-keys<>`.
            Expr::ZenSlice(inner) => {
                let k = self.compile_expr(inner)?;
                self.coerce(k, TrKind::Obj)?;
                self.ops.push(TrOp::ZenSlice);
                Some(TrKind::Obj)
            }
            Expr::WhateverCurry(body, _) => self.compile_whatever_closure(e, body),
            Expr::AssignExpr {
                name,
                expr,
                is_bind,
            } => {
                if crate::ast::call_result::is_call_result_name(name) {
                    self.note_decline(|| "a store through a call's result".to_string());
                    return None;
                }
                if *is_bind {
                    return self.compile_bind(name, expr);
                }
                self.compile_assign(name, expr)
            }
            other => {
                self.note_decline(|| {
                    let rendered = format!("{other:?}")
                        .split_whitespace()
                        .collect::<Vec<_>>()
                        .join(" ");
                    // Truncate on a char boundary: an `Expr` debug rendering
                    // embeds source text, which need not be ASCII.
                    let cut = rendered
                        .char_indices()
                        .map(|(i, _)| i)
                        .chain(std::iter::once(rendered.len()))
                        .take_while(|i| *i <= 160)
                        .last()
                        .unwrap_or(0);
                    format!("expression {}", &rendered[..cut])
                });
                None
            }
        }
    }

    /// Compile `e` in sink (statement) position: the value is discarded.
    ///
    /// Exists for the one shape that dominates a scanner loop body — a bare
    /// `++$pos` — where emitting the value-yielding form and popping it costs
    /// two extra instructions per ITERATION.
    // ast-walkers: allow -- code generation: emits ops while it descends, it asks no question
    pub(super) fn compile_expr_sink(&mut self, e: &Expr) -> Option<()> {
        if let Expr::Grouped(inner) = e {
            return self.compile_expr_sink(inner);
        }
        if let Expr::Unary { op, expr, .. } | Expr::PostfixOp { op, expr } = e
            && matches!(op, TokenKind::PlusPlus | TokenKind::MinusMinus)
        {
            self.compile_unary(op, expr, true)?;
            return Some(());
        }
        // A control form in sink position leaves nothing, rather than a
        // value on each arm that the join then drops: the arms are sunk too.
        if let Expr::Call { name, args, .. } = e {
            let name = name.resolve();
            match name.as_str() {
                "nqp::if" | "nqp::unless" if args.len() == 2 || args.len() == 3 => {
                    return self.compile_nqp_if_sink(name == "nqp::if", args);
                }
                "nqp::stmts" => {
                    for a in args.iter() {
                        self.compile_expr_sink(a)?;
                    }
                    return Some(());
                }
                _ => {}
            }
        }
        if let Some(done) = self.compile_nqp_loop_sink(e) {
            return done;
        }
        let kind = self.compile_expr(e)?;
        self.drop_top(kind);
        Some(())
    }

    /// Emit a bare `++`/`--` on `name` for its side effect, discarding the
    /// value. Used by a call argument that is an increment
    /// (`nom-ws($text, ++$pos)`), where the callee binds the VARIABLE.
    pub(super) fn compile_unary_sink(&mut self, op: &TokenKind, name: &str) -> Option<()> {
        let e = Expr::Var(name.to_string());
        self.compile_unary(op, &e, true)?;
        Some(())
    }

    /// Where this body's by-name lookups start ([`ClassOperandScope`]).
    ///
    /// [`ClassOperandScope`]: crate::opcode_sites::ClassOperandScope
    // Cost: O(1).
    pub(super) fn class_operand_scope(&self) -> crate::opcode_sites::ClassOperandScope {
        use crate::opcode_sites::ClassOperandScope;
        if self.outer_is_unit {
            ClassOperandScope::UnitRoutine
        } else {
            ClassOperandScope::Routine
        }
    }

    /// A bareword whose value is known at compile time
    /// (`BarewordTerm::Known`). It is a scalar or a type object, so sharing
    /// the constant is exact whatever its type.
    // Cost: O(1) amortized.
    fn compile_known_term(&mut self, v: &Value) -> Option<TrKind> {
        if matches!(v.view(), ValueView::Int(_) | ValueView::Num(_)) {
            return self.compile_literal(v);
        }
        let idx = self.add_const(v.clone());
        self.ops.push(TrOp::ConstObj(idx));
        Some(TrKind::Obj)
    }

    fn compile_literal(&mut self, v: &Value) -> Option<TrKind> {
        match v.view() {
            ValueView::Int(i) => {
                self.ops.push(TrOp::ConstI(i));
                Some(TrKind::Int)
            }
            ValueView::Num(n) => {
                self.ops.push(TrOp::ConstI(n.to_bits() as i64));
                Some(TrKind::Num)
            }
            // A type object is immutable, so sharing the constant is exact:
            // ADR-0115's folded CORE type names arrive here.
            ValueView::Str(_) | ValueView::Bool(_) | ValueView::Package(_) => {
                let idx = self.add_const(v.clone());
                self.ops.push(TrOp::ConstObj(idx));
                Some(TrKind::Obj)
            }
            _ => {
                let what = if v.is_nil() { "Nil" } else { "composite" };
                self.note_decline(|| format!("a {what} literal"));
                None
            }
        }
    }

    /// A `%`/`@`-sigiled read of one of this frame's own containers.
    fn compile_sigiled_var(&mut self, sigil: char, bare: &str) -> Option<TrKind> {
        let key = format!("{sigil}{bare}");
        let Some(Binding { slot, kind }) = self.binding_of(&key) else {
            // A free `@`/`%` variable of an enclosing scope (JSON::Fast's
            // `@out`, ADR-20992 B.3): read through the free-variable
            // machinery, as a free scalar is. The aggregate is shared, so an
            // `nqp::push_s` onto it writes the enclosing scope's own.
            if matches!(sigil, '@' | '%') && Self::is_plain_outer_name(bare) {
                let idx = self.outer(&key);
                self.ops.push(TrOp::LoadOuter(idx));
                return Some(TrKind::Obj);
            }
            self.note_decline(|| format!("container {key} is not this frame's"));
            return None;
        };
        self.load(slot, kind);
        Some(kind)
    }

    pub(super) fn compile_var(&mut self, name: &str) -> Option<TrKind> {
        if let Some(Binding { slot, kind }) = self.binding_of(name) {
            self.load(slot, kind);
            if kind == TrKind::Obj && self.nqp_bound.contains(&slot) {
                self.nqp_sourced = true;
            }
            return Some(kind);
        }
        // A routine's topic, match and error variables (and the capture views
        // of its `$/`) are its own, initially unset -- never a free variable
        // of its declaring scope, and never its caller's (ADR-12529 phase 3).
        // No slot stands in for them, and TRIR pushes no frame root that
        // could own them, so a by-name read would answer with the caller's.
        if name == "_" || name == "¢" || crate::symbol::is_routine_scoped_implicit_var(name) {
            self.note_decline(|| format!("the routine-owned ${name}"));
            return None;
        }
        // A dynamic variable (`$*ALLOW-JSONC` arrives as `*ALLOW-JSONC`) is
        // a by-name read of the dynamic scope, which no slot can stand in
        // for; read it where it is.
        if let Some(bare) = name.strip_prefix('*')
            && !bare.is_empty()
            && bare.starts_with(|c: char| c.is_alphabetic() || c == '_')
        {
            let idx = self.add_const(Value::str(name.to_string()));
            self.ops.push(TrOp::LoadDynamic(idx));
            return Some(TrKind::Obj);
        }
        // A free variable: resolved once per invocation rather than per
        // access (ADR-0110 §3.1). Only a plain, unqualified, sigil-less
        // scalar name reaches here — anything with a `::`, a sigil or a
        // twigil is a package/dynamic/pseudo-package access, which TRIR does
        // not serve.
        if !Self::is_plain_outer_name(name) {
            self.note_decline(|| format!("free variable {name}"));
            return None;
        }
        let idx = self.outer(name);
        self.ops.push(TrOp::LoadOuter(idx));
        Some(TrKind::Obj)
    }

    /// Whether `name` (not a binding of this frame) is a free variable TRIR
    /// serves as an outer: a plain, unqualified, sigil-less scalar name.
    // Cost: O(n), n = length of `name`.
    /// `$x = EXPR` on a free scalar of an enclosing scope (ADR-20992 B.3's
    /// write half, JSON::Fast's `$comma = ...`): the value is stored through
    /// the variable's shared cell (`TrOp::StoreOuter`), which the seed
    /// requires the binding to be. Leaves nothing on a bank.
    pub(super) fn compile_outer_assign(&mut self, name: &str, expr: &Expr) -> Option<()> {
        // The routine-owned implicit variables are never a free variable
        // (see `compile_var`), and a sigiled, twigiled or qualified name is
        // not a plain lexical scalar.
        if name == "_"
            || name == "¢"
            || crate::symbol::is_routine_scoped_implicit_var(name)
            || !Self::is_plain_outer_name(name)
            // `(x = 5)` of a `\x` names the parameter or term, not a `$x`.
            || self.binding_of(&super::params::sigilless_key(name)).is_some()
            || self
                .binding_of(&super::params::sigilless_local_key(name))
                .is_some()
        {
            let n = name.to_string();
            self.note_decline(|| format!("assignment to non-local {n}"));
            return None;
        }
        let got = self.compile_expr(expr)?;
        self.coerce(got, TrKind::Obj)?;
        // The store itemizes: what a `Nil` resets to is the variable's to say.
        let idx = self.outer(name);
        self.outers[idx as usize].written = true;
        self.ops.push(TrOp::StoreOuter(idx));
        Some(())
    }

    pub(super) fn is_plain_outer_name(name: &str) -> bool {
        !(name.is_empty()
            || name.starts_with(['$', '@', '%', '&', '*', '?', '!', '.', '='])
            || crate::qualified::is_qualified(crate::symbol::Symbol::intern(name)))
    }

    /// `a ?? b !! c`, and the shared lowering behind `&&`/`||`.
    fn compile_ternary(&mut self, c: &Expr, t: &Expr, e: &Expr) -> Option<TrKind> {
        self.compile_truth(c)?;
        let branch_at = self.ops.len();
        self.ops.push(TrOp::JumpIfFalseI(0));
        let tk = self.compile_expr(t)?;
        let jump_end_at = self.ops.len();
        self.ops.push(TrOp::Jump(0));
        let else_at = self.ops.len() as u32;
        let ek = self.compile_expr(e)?;
        // `unify_arms` may have inserted a box before the `then` arm's jump,
        // which moves everything at or past it — including that jump.
        let (unified, shifted) = self.unify_arms(tk, ek, jump_end_at)?;
        let jump_end_at = jump_end_at + shifted;
        let else_at = else_at + shifted as u32;
        let end = self.ops.len() as u32;
        match &mut self.ops[branch_at] {
            TrOp::JumpIfFalseI(x) => *x = else_at,
            _ => return None,
        }
        match &mut self.ops[jump_end_at] {
            TrOp::Jump(x) => *x = end,
            _ => return None,
        }
        Some(unified)
    }

    /// Unbox a value an `nqp::` op just produced, where `iarg` coercion IS
    /// the op's semantics. Leaves anything else alone.
    pub(super) fn narrow_nqp_result(&mut self, kind: TrKind) -> TrKind {
        if kind == TrKind::Obj && self.nqp_sourced {
            self.ops.push(TrOp::UnboxI);
            self.nqp_sourced = false;
            return TrKind::Int;
        }
        kind
    }

    /// Reduce the top of a bank to an int-bank 0/1 truth value.
    ///
    /// Only for kinds whose truth Raku settles without dispatch: a native
    /// number is false at 0. A boxed operand declines, because `.Bool` on one
    /// is a method call.
    pub(super) fn truthy(&mut self, kind: TrKind) -> Option<()> {
        match kind {
            TrKind::Int => Some(()),
            TrKind::Num => {
                self.ops.push(TrOp::NumToInt);
                Some(())
            }
            // A boxed condition's truth is the interpreter's own rule, not
            // one TRIR reproduces: `eval_truthy` is what `JumpIfFalse` uses,
            // including a `.Bool` override and a `Failure` being marked
            // handled.
            TrKind::Obj => {
                self.ops.push(TrOp::TruthyObj);
                Some(())
            }
        }
    }

    fn compile_assign(&mut self, name: &str, expr: &Expr) -> Option<TrKind> {
        let Some(Binding { slot, kind }) = self.binding_of(name) else {
            self.compile_outer_assign(name, expr)?;
            let idx = self.outer(name);
            self.ops.push(TrOp::LoadOuter(idx));
            return Some(TrKind::Obj);
        };
        if self.slot_is_readonly_param(slot, kind) {
            let n = name.to_string();
            self.note_decline(|| format!("assignment to the read-only parameter {n}"));
            return None;
        }
        self.check_not_bound(slot, kind, name)?;
        let got = self.compile_expr_for(expr, kind)?;
        let tn = self.native_type_name(slot);
        self.coerce_store(got, kind, tn)?;
        if kind == TrKind::Obj && !name.starts_with(['@', '%']) {
            self.itemize_assigned(got, expr);
        }
        self.store(slot, kind);
        self.load(slot, kind);
        Some(kind)
    }

    fn compile_call(&mut self, name: &str, args: &[Expr]) -> Option<TrKind> {
        match name {
            // Lexotic, not a call: see `ret.rs`.
            "return" => self.compile_return(args),
            // `return-rw` hands the caller the CONTAINER it names; a TRIR
            // value has none, and the generic call's control exception is
            // not a lexotic return here.
            "return-rw" => {
                self.note_decline(|| "return-rw returns a container".to_string());
                None
            }
            "nqp::stmts" => self.compile_nqp_stmts(args),
            // A loop form whose value is used is a lazy Seq in rakudo (#9415);
            // sink and tail positions are compiled by `compile_expr_sink` /
            // `compile_expr_tail` instead.
            "nqp::while" | "nqp::until" | "nqp::repeat_while" | "nqp::repeat_until" => {
                self.note_decline(|| format!("{name} in value position"));
                None
            }
            "nqp::if" | "nqp::unless" if args.len() == 2 || args.len() == 3 => {
                self.compile_nqp_if(name == "nqp::if", args)
            }
            // `nqp::ifnull(a, b)` is lazy in `b`: rakudo's idiom installs a
            // fresh store only when there is none, and evaluating both arms
            // would install one over a live store.
            // `nqp::defor(a, b)` is the same lowering (`a // b`).
            "nqp::ifnull" | "nqp::defor" if args.len() == 2 => {
                let ak = self.compile_expr(&args[0])?;
                self.coerce(ak, TrKind::Obj)?;
                self.ops.push(TrOp::DupObj);
                self.ops.push(TrOp::TruthyDefined);
                let keep_at = self.ops.len();
                self.ops.push(TrOp::JumpIfTrueI(0));
                self.ops.push(TrOp::PopObj);
                let bk = self.compile_expr(&args[1])?;
                self.coerce(bk, TrKind::Obj)?;
                let end = self.ops.len() as u32;
                match &mut self.ops[keep_at] {
                    TrOp::JumpIfTrueI(x) => *x = end,
                    _ => return None,
                }
                Some(TrKind::Obj)
            }
            _ => {
                if name.starts_with("nqp::") {
                    // An empty-parens call (`nqp::list()`) carries the
                    // parser's Test call-site marker, which no nqp op takes.
                    if args.iter().any(super::inline::is_callsite_marker) {
                        let args: Vec<Expr> = args
                            .iter()
                            .filter(|a| !super::inline::is_callsite_marker(a))
                            .cloned()
                            .collect();
                        return self.compile_nqp_value_op(name, &args);
                    }
                    return self.compile_nqp_value_op(name, args);
                }
                if self.inline_subs.contains_key(name) {
                    return self.compile_inline_call(name, args);
                }
                self.compile_routine_call(name, args)
            }
        }
    }
}
