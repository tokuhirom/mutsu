//! Source names of the variable operands of numeric infix ops, recorded so the
//! "Use of uninitialized value $x of type Any in numeric context" warning can
//! name the variable the way rakudo's does (#9359). The runtime value is
//! already decontainerized by the time the op sees it, so the name has to come
//! from the source; see `CompiledCode::numeric_operand_names`.
use super::*;
mod literal;
mod slice;
use literal::literal_item;
use mutsu_core::operand_path::{self, OperandKey};

impl Compiler {
    /// The rakudo spelling (`$x`, `$*x`, `$!x`) of a plain scalar variable
    /// operand, or `None` for anything else (an element, a call, a sigilless
    /// name, a placeholder parameter, a compiler temporary).
    fn numeric_operand_name(&self, expr: &Expr) -> Option<Symbol> {
        let Expr::Var(name) = expr else {
            return None;
        };
        // A WhateverCode operand can alias the caller's container. Only
        // its descriptor can name it, never the generated parameter.
        if name
            .strip_prefix("__wc_")
            .is_some_and(|n| n.parse::<usize>().is_ok())
        {
            return Some(Symbol::intern(&format!("\\{name}")));
        }
        if name.is_empty()
            || name.starts_with('^')
            || name.contains("__")
            || name.starts_with(crate::term_names::TERM_PREFIX)
        {
            return None;
        }
        // A readonly parameter (`sub f($x)`, `for @a -> $e`) and `my $x := 5`
        // are bound to the value.
        if self.is_readonly_loop_param_var(expr) || self.is_readonly_scalar_param(name) {
            return None;
        }
        if self.inline_callback_params.contains(name) {
            return None;
        }
        if name == "_"
            && let Some(&slot) = self.local_map.get("_")
            && let Some(held) = self.code.local_sym(slot as usize)
            && (held == crate::symbol::wk::loop_topic() || held == crate::symbol::wk::for_topic())
        {
            return self
                .loop_element_name(slot)
                .or_else(|| Some(Symbol::intern(&operand_path::encode_topic(slot))));
        }
        if name == "_"
            && let Some(&slot) = self.local_map.get("_")
            && self.code.local_sym(slot as usize) == Some(crate::symbol::wk::given_topic())
        {
            return self.given_source_name(slot);
        }
        // A block's own `$_` is its readonly parameter, unless the block
        // assigned it: only what the topic aliases names it.
        if name == "_"
            && (self.inline_callback_topic
                || (self.in_closure_body
                    && !self.topic_is_outer
                    && !self.local_map.contains_key("_")))
            && !self.code.ops.iter().any(|op| {
                matches!(op, OpCode::SetGlobal(idx, _)
                    if self.code.constants[*idx as usize].as_str() == Some("_"))
            })
        {
            return Some(Symbol::intern("\\_"));
        }
        Some(Symbol::intern(&format!("${name}")))
    }

    /// The element an enclosing `for @a[0]` binds to the topic in `topic_slot`.
    // Cost: O(d), d = ops emitted since the loop was entered.
    fn loop_element_name(&self, topic_slot: u32) -> Option<Symbol> {
        let enter = self.code.ops.iter().rposition(
            |op| matches!(op, OpCode::ForLoop(spec) if spec.topic_local == Some(topic_slot)),
        )?;
        let OpCode::ForElementSource(Some(name_idx)) = self.code.ops.get(enter.checked_sub(1)?)?
        else {
            return None;
        };
        let name = self.code.constants.get(*name_idx as usize)?.as_str()?;
        Some(Symbol::intern(name))
    }

    /// The variable the slot-held topic of an enclosing `given` aliases
    /// (`given $u { .Str }`), or `None` for a topic with no variable behind it.
    // Cost: O(d), d = ops emitted since the `given` was entered.
    fn given_source_name(&self, topic_slot: u32) -> Option<Symbol> {
        let enter = self.code.ops.iter().rposition(|op| match op {
            OpCode::GivenEnter { slot, .. } => *slot == topic_slot,
            OpCode::Given {
                topic_slot: Some(slot),
                ..
            } => *slot == topic_slot,
            _ => false,
        })?;
        let OpCode::TagContainerRef(name_idx, _) = self.code.ops.get(enter.checked_sub(1)?)? else {
            return None;
        };
        let source = self.code.constants.get(*name_idx as usize)?.as_str()?;
        (!source.contains("__") && source.starts_with(|c: char| c.is_alphabetic() || c == '_'))
            .then(|| Symbol::intern(&format!("${source}")))
    }

    /// The rakudo spelling of an interpolated part for the "Use of
    /// uninitialized value ... in string context" warning: `$x` for a scalar
    /// variable, an encoded path for an element (`%h{'k'}`, `@a[$i]`).
    pub(super) fn interpolation_part_name(&self, part: &Expr) -> Option<Symbol> {
        match part {
            Expr::Var(_) => self.numeric_operand_name(part),
            // `(my $x = Int).Str`, and an interpolated `{$x}` block.
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::VarDecl { name, .. } => self.numeric_operand_name(&Expr::Var(name.clone())),
                Stmt::Block(body) => match body.as_slice() {
                    [Stmt::Expr(tail)] | [Stmt::SetLine(..), Stmt::Expr(tail)] => {
                        self.numeric_operand_name(tail)
                    }
                    _ => None,
                },
                _ => None,
            },
            // A sigilless alias (`my \\r = $u`) reports what it is bound to.
            Expr::BareWord(name) => {
                let key = self.sigilless_storage_key(name);
                self.local_map
                    .contains_key(&key)
                    .then(|| Symbol::intern(&format!("\\{key}")))
            }
            Expr::CodeVar(name) if !name.contains("::") => {
                Some(Symbol::intern(&format!("&{name}")))
            }
            Expr::Index { .. } => self.element_operand_path(part),
            _ => None,
        }
    }

    /// Record the receiver's name of the method call about to be emitted, for
    /// the same warning raised by `$x.Str` / `$x.Numeric`. `method` is `None`
    /// for a name known only at run time (`$x."$m"()`).
    pub(super) fn note_coercion_receiver(
        &mut self,
        method: Option<&str>,
        args: &[Expr],
        receiver: &Expr,
    ) {
        if args.is_empty()
            && method.is_none_or(|m| matches!(m, "Str" | "Stringy" | "Numeric" | "Int"))
        {
            let name = self.interpolation_part_name(receiver.peel_parens());
            self.code.note_interp_part_names(vec![name]);
        }
    }

    /// [`Self::note_coercion_receiver`] for `Int($x)`: the argument of a call
    /// of the type `callee` that is about to be emitted.
    pub(super) fn note_coercer_argument(&mut self, callee: Symbol, args: &[Expr]) {
        if let [arg] = args
            && callee
                .with_str(|n| matches!(n, "Str" | "Stringy" | "Numeric" | "Int" | "Real" | "UInt"))
        {
            let name = self.interpolation_part_name(arg.peel_parens());
            self.code.note_interp_part_names(vec![name]);
        }
    }

    /// [`Self::note_coercion_receiver`] for the routine call `name(ARG)` about
    /// to be emitted. These are the routines whose candidate reads its argument
    /// as `x.Numeric`, the container kept; `floor` and `log` take it by value.
    // Cost: O(1), a scan of a constant list.
    pub(super) fn note_numifying_call(&mut self, name: &str, args: &[Expr]) {
        if let [arg] = args
            && matches!(
                name,
                "abs"
                    | "sign"
                    | "sqrt"
                    | "sin"
                    | "cos"
                    | "tan"
                    | "sec"
                    | "cosec"
                    | "cotan"
                    | "sinh"
                    | "cosh"
                    | "tanh"
                    | "sech"
                    | "cosech"
                    | "cotanh"
                    | "asin"
                    | "acos"
                    | "atan"
                    | "asec"
                    | "acosec"
                    | "acotan"
                    | "asinh"
                    | "acosh"
                    | "atanh"
                    | "asech"
                    | "acosech"
                    | "acotanh"
            )
        {
            let operand = self.interpolation_part_name(arg.peel_parens());
            self.code.note_interp_part_names(vec![operand]);
        }
    }

    /// [`Self::note_coercion_receiver`] for the text of the `s///` or `S///`
    /// that is about to be emitted.
    // Cost: O(1).
    pub(super) fn note_subst_subject(&mut self, subject: Option<Option<Symbol>>) {
        let name = subject.unwrap_or_else(|| Some(Symbol::intern("$_")));
        self.code.note_interp_part_names(vec![name]);
    }

    /// [`Self::note_coercion_receiver`] for the key of the element op that is
    /// about to be emitted: `%h{$key}` with an undefined `$key`.
    pub(super) fn note_subscript_key(&mut self, index: &Expr, is_positional: bool) {
        if !is_positional {
            let name = self.subscript_key_name(index);
            self.code.note_interp_part_names(vec![name]);
        }
    }

    /// What the source calls the key `index`; a temporary that holds a key is
    /// called what the key was.
    // Cost: as `interpolation_part_name`.
    fn subscript_key_name(&self, index: &Expr) -> Option<Symbol> {
        match index.peel_parens() {
            Expr::Var(held) if held.starts_with("__mutsu_") => {
                self.held_key_names.get(held.as_str()).copied()
            }
            key => self.interpolation_part_name(key),
        }
    }

    /// The temporary `held` is about to take the value of the key `index`.
    // Cost: as `interpolation_part_name`.
    pub(super) fn note_held_key(&mut self, held: &str, index: &Expr) {
        if let Some(name) = self.subscript_key_name(index) {
            self.held_key_names.insert(held.to_string(), name);
        }
    }

    /// [`Self::note_coercion_receiver`] for `@a>>.Str`: its receivers are the
    /// elements of the array or hash variable `target`.
    pub(super) fn note_hyper_coercion_receiver(
        &mut self,
        method: &str,
        args: &[Expr],
        target: &Expr,
    ) {
        let root = match target.peel_parens() {
            Expr::ArrayVar(name) => Self::spelled_container('@', name),
            Expr::HashVar(name) => Self::spelled_container('%', name),
            _ => return,
        };
        if args.is_empty() && matches!(method, "Str" | "Stringy" | "Numeric" | "Int") {
            let element = operand_path::encode(&root, &[(true, OperandKey::FromEnd)]);
            self.code
                .note_interp_part_names(vec![Some(Symbol::intern(&element))]);
        }
    }

    /// The variable `name` of `sigil`; `%.h` reads the attribute's own
    /// container, `%!h`.
    // Cost: O(n), n = `name` length.
    fn spelled_container(sigil: char, name: &str) -> String {
        match name.strip_prefix('.') {
            Some(attribute) => format!("{sigil}!{attribute}"),
            None => format!("{sigil}{name}"),
        }
    }

    /// Record the operand names of the infix `opcode` about to be emitted, when
    /// it numifies or stringifies its operands' containers. `left` is `None` when the left operand is the result of the
    /// previous op in a flattened chain (`$a + $b + $c`).
    pub(super) fn note_numeric_operands(
        &mut self,
        opcode: &OpCode,
        left: Option<&Expr>,
        right: &Expr,
    ) {
        if !matches!(
            opcode,
            OpCode::Add
                | OpCode::Sub
                | OpCode::Mul
                | OpCode::Div
                | OpCode::Mod
                | OpCode::Pow
                | OpCode::NumEq
                | OpCode::NumNe
                | OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
                | OpCode::Gcd
                | OpCode::Lcm
                | OpCode::DivisibleBy
                | OpCode::NotDivisibleBy
                | OpCode::Spaceship
                | OpCode::Cmp
                | OpCode::Leg
                | OpCode::StrEq
                | OpCode::StrNe
                | OpCode::StrLt
                | OpCode::StrLe
                | OpCode::StrGt
                | OpCode::StrGe
                | OpCode::StringRepeat
        ) {
            return;
        }
        let names = [
            left.and_then(|e| self.interpolation_part_name(e)),
            self.interpolation_part_name(right),
        ];
        self.code.note_numeric_operand_names(names);
    }

    /// [`Self::note_numeric_operands`] for the fused string comparison that
    /// was emitted last.
    // Cost: as `interpolation_part_name`.
    pub(super) fn note_fused_operands(&mut self, left: &Expr, right: &Expr) {
        let names = [
            self.interpolation_part_name(left),
            self.interpolation_part_name(right),
        ];
        self.code.note_last_op_operand_names(names);
    }

    /// [`Self::note_numeric_operands`] for the hyper operator that was emitted
    /// last.
    // Cost: as `interpolation_part_name`.
    pub(super) fn note_hyper_operands(&mut self, left: &Expr, right: &Expr) {
        if matches!(self.code.ops.last(), Some(OpCode::HyperOp { .. })) {
            self.note_fused_operands(left, right);
            self.note_slice_operands(left, right);
        }
    }

    /// [`Self::note_coercion_receiver`] for the one argument of the `put` or
    /// `print` that is about to be emitted.
    // Cost: as `interpolation_part_name`.
    pub(super) fn note_printed_operand(&mut self, args: &[Expr]) {
        if let [arg] = args {
            let name = self.interpolation_part_name(arg.peel_parens());
            self.code.note_interp_part_names(vec![name]);
        }
    }

    /// The encoded path (`mutsu_core::operand_path`) of an element operand
    /// whose variable and keys the source spells; `None` when a part of it is
    /// computed.
    // Cost: O(d + n), d = subscripts, n = items of a literal root.
    fn element_operand_path(&self, element: &Expr) -> Option<Symbol> {
        self.operand_path_from(element, Vec::new())
    }

    fn operand_path_from(
        &self,
        element: &Expr,
        mut steps: Vec<(bool, OwnedKey)>,
    ) -> Option<Symbol> {
        let mut at = element.peel_parens();
        let root = loop {
            match at {
                Expr::Index {
                    target,
                    index,
                    is_positional,
                    ..
                } => {
                    steps.push((*is_positional, Self::element_operand_key(index)?));
                    at = target.peel_parens();
                }
                Expr::ArrayVar(name) => break Self::spelled_container('@', name),
                Expr::ArrayLiteral(items) | Expr::CaptureLiteral(items, _) => {
                    let (positional, key) = steps.pop()?;
                    at = literal_item(
                        items,
                        matches!(at, Expr::CaptureLiteral(..)),
                        positional,
                        key,
                    )?
                    .peel_parens();
                    if steps.is_empty() && !matches!(at, Expr::Index { .. }) {
                        return self.numeric_operand_name(at);
                    }
                }
                Expr::HashVar(name) => break Self::spelled_container('%', name),
                Expr::Var(name) if !name.is_empty() && !name.contains("__") => {
                    break name.clone();
                }
                _ => return None,
            }
        };
        steps.reverse();
        let steps: Vec<_> = steps
            .iter()
            .map(|(positional, key)| (*positional, key.borrowed()))
            .collect();
        Some(Symbol::intern(&operand_path::encode(&root, &steps)))
    }

    /// The key a subscript spells: a literal, a variable (plus or minus an
    /// `Int`), or a place counted from the end.
    // Cost: O(|key|).
    fn element_operand_key(index: &Expr) -> Option<OwnedKey> {
        match index.peel_parens() {
            Expr::Literal(key) => {
                let text = match key.view() {
                    crate::ast::LitView::Str(text) => text.to_string(),
                    _ => key.as_int()?.to_string(),
                };
                operand_path::encodes(&text).then_some(OwnedKey::Literal(text))
            }
            Expr::Var(name) => Some(OwnedKey::Variable(name.clone(), 0)),
            Expr::Binary {
                left, op, right, ..
            } => {
                let (Expr::Var(name), Expr::Literal(by)) = (left.as_ref(), right.as_ref()) else {
                    return None;
                };
                let by = by.as_int()?;
                match op {
                    TokenKind::Plus => Some(OwnedKey::Variable(name.clone(), by)),
                    TokenKind::Minus => Some(OwnedKey::Variable(name.clone(), by.checked_neg()?)),
                    _ => None,
                }
            }
            Expr::WhateverCurry(body, _) => {
                if let Expr::Binary {
                    left,
                    op: TokenKind::Minus,
                    right,
                    ..
                } = body.as_ref()
                    && matches!(left.as_ref(), Expr::WhateverArg)
                    && let Expr::Literal(n) = right.as_ref()
                {
                    return Some(OwnedKey::OffsetFromEnd(n.as_int()?.try_into().ok()?));
                }
                Some(OwnedKey::FromEnd)
            }
            _ => None,
        }
    }
}

/// An [`OperandKey`] that owns its text.
enum OwnedKey {
    OffsetFromEnd(usize),
    Literal(String),
    Variable(String, i64),
    FromEnd,
}

impl OwnedKey {
    // Cost: O(1).
    fn borrowed(&self) -> OperandKey<'_> {
        match self {
            OwnedKey::Literal(text) => OperandKey::Literal(text),
            OwnedKey::Variable(name, offset) => OperandKey::Variable(name, *offset),
            OwnedKey::FromEnd => OperandKey::FromEnd,
            OwnedKey::OffsetFromEnd(n) => OperandKey::OffsetFromEnd(*n),
        }
    }
}
