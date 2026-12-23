//! Whether a closure body can observe its captured env at all (#22833).
//!
//! A closure literal snapshots its creator's env when it is built
//! (`Interpreter::capture_closure_env`): its free variables, the volatile
//! system names and the narrow frame tiers it was created in. A body like
//! `*.WHICH`, `* * 2` or `-> $x { $x + 1 }` names nothing of its creator: it
//! reads its own parameter, constants, and calls methods on values. For such a
//! body the snapshot is unobservable, so the closure can be built with an
//! empty env, and everything computed from that env (the inline map/grep
//! plan's captures) is the same for every closure of the body.
//!
//! The predicate is a whitelist: every op of the body must be one that reads
//! no name, and the chunk must carry none of the flags that reach a name
//! another way. An op outside the list makes the body capture as before.

use super::{CompiledCode, OpCode};
use crate::value::ValueView;

/// Methods that write their caller's `$/` (`$x.match(...)`,
/// `$x.subst(...)`): in a block, that `$/` is the creator's, reached through
/// the capture.
const CALLER_MATCH_WRITERS: &[&str] = &["match", "subst", "subst-mutate", "Match"];

impl CompiledCode {
    /// The body reads nothing through its captured env (see the module doc).
    /// Memoized per chunk.
    // Cost: O(1) after the first call, which is O(o), o = ops.
    pub fn capture_free_closure(&self) -> bool {
        *self
            .capture_free_closure_memo
            .get_or_init(|| self.compute_capture_free_closure())
    }

    // Cost: O(o + f), o = ops, f = free variables and locals.
    fn compute_capture_free_closure(&self) -> bool {
        if self.is_routine
            || self.needs_reflective_capture
            || self.static_name_lookup
            || self.uses_routine_state
            || self.reads_routine_magical
            || self.is_supply_block_body
            || !self.closure_compiled_codes.is_empty()
            || !self.free_var_syms.is_empty()
            || !self.upvalue_syms.is_empty()
            || !self.lexsub_refs.is_empty()
            || !self.state_locals.is_empty()
            || !self.outer_ref_names.is_empty()
        {
            return false;
        }
        // A block that reads a topic it does not declare shares its
        // creator's (`Interpreter::topic_container_cell`).
        if self.reads_topic && !self.locals_sym.contains(&crate::symbol::wk::topic()) {
            return false;
        }
        self.ops.iter().all(|op| self.op_reads_no_name(op))
    }

    // Cost: O(1).
    fn op_reads_no_name(&self, op: &OpCode) -> bool {
        match op {
            OpCode::CallMethod {
                name_idx,
                modifier_idx: None,
                ..
            }
            | OpCode::CallMethodMut {
                name_idx,
                modifier_idx: None,
                target_slot: Some(_),
                ..
            } => self.plain_method_name(*name_idx),
            OpCode::GetLocal(_)
            | OpCode::LoadConst(_)
            | OpCode::LoadNil
            | OpCode::LoadTrue
            | OpCode::LoadFalse
            | OpCode::Add
            | OpCode::Sub
            | OpCode::Mul
            | OpCode::Div
            | OpCode::Mod
            | OpCode::Pow
            | OpCode::Negate
            | OpCode::IntDiv
            | OpCode::IntMod
            | OpCode::Concat
            | OpCode::NumEq
            | OpCode::NumNe
            | OpCode::NumLt
            | OpCode::NumLe
            | OpCode::NumGt
            | OpCode::NumGe
            | OpCode::StrEq
            | OpCode::StrNe
            | OpCode::StrLt
            | OpCode::StrGt
            | OpCode::StrLe
            | OpCode::StrGe
            | OpCode::Spaceship
            | OpCode::Cmp
            | OpCode::Leg
            | OpCode::Not
            | OpCode::BoolCoerce
            | OpCode::NumCoerce
            | OpCode::StrCoerce
            | OpCode::MakePair
            | OpCode::ContainerizePair
            | OpCode::Dup
            | OpCode::ReplaceBelow(_)
            | OpCode::Pop
            | OpCode::Jump(_)
            | OpCode::JumpIfFalse(_)
            | OpCode::JumpIfTrue(_) => true,
            _ => false,
        }
    }

    /// A method resolved on its receiver alone: not private (`!m`), not a
    /// meta-method (`^m`), not qualified (`A::m`), and not one that writes the
    /// caller's `$/`.
    // Cost: O(1).
    fn plain_method_name(&self, name_idx: u32) -> bool {
        let Some(ValueView::Str(name)) = self.constants.get(name_idx as usize).map(|v| v.view())
        else {
            return false;
        };
        let name = name.as_str();
        !name.is_empty()
            && !name.starts_with('!')
            && !name.starts_with('^')
            && !crate::qualified::is_qualified_str(name)
            && !CALLER_MATCH_WRITERS.contains(&name)
    }
}
