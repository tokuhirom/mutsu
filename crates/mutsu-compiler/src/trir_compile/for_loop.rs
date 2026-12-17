//! `for EXPR { ... }` with the implicit topic in a TRIR body (ADR-20992 B.2).
//!
//! The loop is two ops around the body:
//!
//! ```text
//!     <iterable>              ; boxed
//!     ForInit { iter, pos }   ; pops it into two hidden slots
//! head:
//!     ForNext { iter, pos, topic, alias, exit }
//!     <body>                  ; `$_` reads `topic`
//!     Jump(head)
//! exit:
//! ```
//!
//! A plain `List` / `Array` is read in place by index, one element per
//! iteration, as the bytecode loop's live iteration reads it
//! (`ForItemIter::Live`); anything else is iterated through its `.iterator`'s
//! `pull-one`, which is what `for` is in Raku. Which one is decided when the
//! loop is entered, not when the routine is compiled, and neither bails: a
//! lazy or streamed source keeps its interleaving with the body.
//!
//! The topic is the element's container when the source is an `Array` whose
//! elements the body could reach by alias (the bytecode loop's
//! `ForElementAlias::ArrayValue`), and its value otherwise. It is a
//! read-only slot: a direct write to `$_` declines the routine, and a callee
//! that binds it `is rw` or sigilless gets exactly what the slot holds -- the
//! element's container, or an immutable value it must refuse to write, as on
//! the untyped path.

use super::TrirCompiler;
use crate::ast::{ForMode, Stmt};
use crate::trir_ir::{TrKind, TrOp};

impl TrirCompiler<'_> {
    /// Compile a `for` statement in sink position, or decline.
    pub(super) fn compile_for(&mut self, stmt: &Stmt) -> Option<()> {
        let Stmt::For {
            iterable,
            param,
            param_def,
            params,
            params_def,
            body,
            label,
            mode,
            rw_block,
            explicit_zero_params,
            uses_block_magic,
            ..
        } = stmt
        else {
            return None;
        };
        if param.is_some()
            || param_def.is_some()
            || !params.is_empty()
            || !params_def.is_empty()
            || label.is_some()
            || *mode != ForMode::Normal
            || *rw_block
            || *explicit_zero_params
            || *uses_block_magic
        {
            self.note_decline(|| "a `for` loop with a signature, label or mode".to_string());
            return None;
        }
        // The iterable is a method result (`positional.list`), a sigilless
        // name (`pairs`) or an `@` variable. A `$` scalar is itemized --
        // `for $x` is one iteration over the whole value -- which a TRIR
        // slot does not record, so it and every other form decline.
        let shape_ok = match iterable {
            crate::ast::Expr::MethodCall { .. } | crate::ast::Expr::BareWord(_) => true,
            crate::ast::Expr::Var(n) => n.starts_with('@'),
            _ => false,
        };
        if !shape_ok {
            self.note_decline(|| "a `for` loop over this iterable form".to_string());
            return None;
        }
        // `for X.list`: the `.list` is called by `ForInit`, which reads a
        // gather `Seq`'s list lazily as the bytecode `CallMethod` does. The
        // receiver is read for its value, as a method receiver is.
        let list_receiver = match iterable {
            crate::ast::Expr::MethodCall {
                target,
                name,
                args,
                modifier: None,
                ..
            } if args.is_empty() && name.as_str() == "list" => Some(target.as_ref()),
            _ => None,
        };
        let it = match list_receiver {
            Some(target) => self.compile_nqp_operand(target)?,
            None => self.compile_expr(iterable)?,
        };
        self.coerce(it, TrKind::Obj)?;
        let n = self.n_obj;
        let iter = self.alloc(&format!("\u{0}for-iter-{n}"), TrKind::Obj);
        let pos = self.alloc(&format!("\u{0}for-pos-{n}"), TrKind::Int);
        self.ops.push(TrOp::ForInit {
            iter,
            pos,
            via_list: list_receiver.is_some(),
        });
        // The body is its own scope: a `my` in it, and the topic, are gone
        // once the loop is left.
        let saved = self.locals.clone();
        let topic = self.alloc("_", TrKind::Obj);
        self.readonly_slots.push((topic, TrKind::Obj));
        // Bind the element's container only when the body could tell it
        // from a copy -- the bytecode loop's own test (#14495).
        let alias = !crate::compiler::for_topic_alias::topic_alias_unobservable(body);
        let head = self.ops.len() as u32;
        self.ops.push(TrOp::ForNext {
            iter,
            pos,
            topic,
            alias,
            exit: 0,
        });
        let compiled = self.compile_body(body, true);
        self.locals = saved;
        compiled?;
        self.ops.push(TrOp::Jump(head));
        let end = self.ops.len() as u32;
        match &mut self.ops[head as usize] {
            TrOp::ForNext { exit, .. } => *exit = end,
            _ => return None,
        }
        Some(())
    }
}
