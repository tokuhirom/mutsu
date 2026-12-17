//! The value of a `BEGIN` the loader runs while it parses a `Str.AST` unit
//! (ADR-18342): the unit-tail form of a `BEGIN` statement, for the program
//! fragment that runs it.

use super::*;

impl Compiler {
    /// Compile the `BEGIN` phaser with `body` (lexical scope `scope`) as the
    /// fragment's tail: as [`Self::compile_check_phaser`] does, so a failure is
    /// the same `X::Comp::BeginTime`, but leaving the body's value on the
    /// stack, which the run hands back. Its value is the constant of its site
    /// in the unit (ADR-0134), so `{ BEGIN 42 }` still gives 42 there.
    // Cost: as compiling `body`.
    pub(super) fn compile_parse_time_begin_value(&mut self, body: &[Stmt], scope: u32) {
        if self.emit_block_placeholder_die(body) {
            return;
        }
        let start_idx = self.code.emit(OpCode::CheckPhaserStart {
            end_ip: 0,
            is_begin: true,
            scope,
            // Its body leaves a value on the stack: a restart cannot jump
            // over it.
            skip_on_restart: false,
        });
        self.compile_block_inline(body);
        self.code.emit(OpCode::CheckPhaserEnd);
        let end_ip = self.code.ops.len() as u32;
        if let OpCode::CheckPhaserStart {
            end_ip: ref mut e, ..
        } = self.code.ops[start_idx]
        {
            *e = end_ip;
        }
    }
}
