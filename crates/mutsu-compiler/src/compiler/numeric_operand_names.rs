//! Source names of the variable operands of numeric infix ops, recorded so the
//! "Use of uninitialized value $x of type Any in numeric context" warning can
//! name the variable the way rakudo's does (#9359). The runtime value is
//! already decontainerized by the time the op sees it, so the name has to come
//! from the source; see `CompiledCode::numeric_operand_names`.
use super::*;

impl Compiler {
    /// The rakudo spelling (`$x`, `$*x`, `$!x`) of a plain scalar variable
    /// operand, or `None` for anything else (an element, a call, a sigilless
    /// name, a placeholder parameter, a compiler temporary).
    fn numeric_operand_name(&self, expr: &Expr) -> Option<Symbol> {
        let Expr::Var(name) = expr else {
            return None;
        };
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
            && self.local_map.get("_").is_some_and(|&slot| {
                self.code.local_sym(slot as usize) == Some(crate::symbol::wk::loop_topic())
            })
        {
            return Some(Symbol::intern("\\_"));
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
            && self.in_closure_body
            && !self.local_map.contains_key("_")
            && !self.code.ops.iter().any(|op| {
                matches!(op, OpCode::SetGlobal(idx)
                    if self.code.constants[*idx as usize].as_str() == Some("_"))
            })
        {
            return Some(Symbol::intern("\\_"));
        }
        Some(Symbol::intern(&format!("${name}")))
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
    /// variable, `%h{'k'}` / `@a[3]` for an element with a literal subscript.
    pub(super) fn interpolation_part_name(&self, part: &Expr) -> Option<Symbol> {
        match part {
            Expr::Var(_) => self.numeric_operand_name(part),
            // `(my $x = Int).Str`, and an interpolated `{$x}` block.
            Expr::DoStmt(stmt) => match stmt.as_ref() {
                Stmt::VarDecl { name, .. } => self.numeric_operand_name(&Expr::Var(name.clone())),
                Stmt::Block(body) => match body.as_slice() {
                    [Stmt::Expr(tail)] => self.interpolation_part_name(tail),
                    [Stmt::SetLine(..), Stmt::Expr(tail)] => self.interpolation_part_name(tail),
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
            Expr::Index {
                target,
                index,
                is_positional,
                ..
            } => {
                let Expr::Literal(key) = index.as_ref() else {
                    return None;
                };
                // `%.h` reads the attribute's own container, `%!h`.
                let spelled = |name: &str| match name.strip_prefix('.') {
                    Some(attribute) => format!("!{attribute}"),
                    None => name.to_string(),
                };
                match (target.as_ref(), *is_positional) {
                    (Expr::HashVar(name), false) => {
                        let crate::ast::LitView::Str(key) = key.view() else {
                            return None;
                        };
                        Some(Symbol::intern(&format!("%{}{{'{key}'}}", spelled(name))))
                    }
                    (Expr::ArrayVar(name), true) => {
                        let i = key.as_int()?;
                        Some(Symbol::intern(&format!("@{}[{i}]", spelled(name))))
                    }
                    _ => None,
                }
            }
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

    /// Record the operand names of the numeric infix `opcode` about to be
    /// emitted. `left` is `None` when the left operand is the result of the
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
        ) {
            return;
        }
        let names = [
            left.and_then(|e| self.interpolation_part_name(e)),
            self.interpolation_part_name(right),
        ];
        self.code.note_numeric_operand_names(names);
    }
}
