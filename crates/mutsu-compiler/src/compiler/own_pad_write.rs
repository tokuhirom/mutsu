//! Writes through `$MY::x`: they reach a variable the scope itself declares,
//! and are refused for one that only a scope around it has.

use super::Compiler;
use crate::ast::Expr;

/// What a write through a `$MY::x` spelling reaches.
pub(super) enum OwnPadWrite {
    /// The scope's own variable, under its plain name.
    Declared(String),
    /// Nothing: the scope has no variable of that name, given with its sigil.
    Missing(String),
}

impl Compiler {
    /// What a write to `name` reaches when it is spelled `$MY::x`, `@MY::x`
    /// or `%MY::x`; `None` for any other name.
    // Cost: O(l) for another name, l = its length; else O(s * n), s = scopes
    // the block is made of, n = names each declares.
    pub(super) fn own_pad_write(&self, name: &str) -> Option<OwnPadWrite> {
        let sigil_len = usize::from(name.starts_with(['@', '%']));
        let (sigil, qualified) = name.split_at(sigil_len);
        let bare = qualified.strip_prefix("MY::")?;
        // `$MY::*x` and `$MY::A::x` name no lexical, and `$_`, `$/` and `$!`
        // are every routine's own.
        if !bare.starts_with(|c: char| c.is_alphabetic() || c == '_')
            || bare == "_"
            || bare.contains("::")
        {
            return None;
        }
        let own = format!("{sigil}{bare}");
        // No scope lists a `for` loop's parameter where it hides a variable
        // around the loop.
        let loop_param = self.for_param_names.iter().any(|param| *param == own);
        Some(if loop_param || self.block_declares(&own) {
            OwnPadWrite::Declared(own)
        } else {
            let shown = if sigil.is_empty() { "$" } else { "" };
            OwnPadWrite::Missing(format!("{shown}{own}"))
        })
    }

    /// Whether the innermost block declares `key`: one of its own scopes, or
    /// of the ones around it that are no block (they hold its parameters).
    // Cost: O(s * n), s = scopes the block is made of, n = names each declares.
    fn block_declares(&self, key: &str) -> bool {
        let mut block_seen = false;
        for frame in self
            .local_scopes
            .iter()
            .rev()
            .chain(self.enclosing_scopes.iter().rev())
        {
            if block_seen && !frame.no_block {
                return false;
            }
            if frame.declares(key) {
                return true;
            }
            block_seen |= !frame.no_block;
        }
        false
    }

    /// Emit the error of a bind to `symbol`, a lexical the scope the source
    /// names does not have. Leaves nothing on the stack.
    // Cost: O(1).
    pub(super) fn emit_missing_lexical_bind(&mut self, symbol: &str) {
        self.compile_expr(&Expr::Call {
            name: crate::symbol::Symbol::intern("die"),
            listop: false,
            args: vec![Expr::Literal(crate::ast::Literal::str(format!(
                "Lexical with name '{symbol}' does not exist in this frame"
            )))],
        });
        self.code.emit(crate::opcode::OpCode::Pop);
    }
}
