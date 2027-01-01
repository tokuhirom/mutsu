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
//!
//! `-> $x { $x + $i }` is one step away: it also reads `$i`, but only through
//! its upvalue array ([`OpCode::GetUpvalue`]). Of the snapshot, such a body can
//! observe the bindings of those variables and nothing else, so its env needs
//! to hold just them ([`CompiledCode::upvalue_only_closure`], #23858).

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

    /// The body reads its creator's variables, and reads each of them only
    /// through its upvalue array, or as the topic `$_` (see the module doc).
    /// False for a body that reads nothing of its creator. Memoized per chunk.
    // Cost: O(1) after the first call, which is O(o + f * u), o = ops, f = free
    // variables, u = upvalues.
    pub fn upvalue_only_closure(&self) -> bool {
        *self
            .upvalue_only_closure_memo
            .get_or_init(|| self.compute_upvalue_only_closure())
    }

    // Cost: O(o + f * u), o = ops, f = free variables, u = upvalues.
    fn compute_upvalue_only_closure(&self) -> bool {
        let topic = crate::symbol::wk::topic();
        (self.reads_outer_topic() || !self.upvalue_syms.is_empty())
            && self.free_var_syms.iter().all(|sym| {
                *sym == topic
                    || (sym.flags() & crate::symbol::flags::PLAIN_USER_LEXICAL != 0
                        && self.upvalue_syms.contains(sym))
            })
            && self.names_nothing_by_flag()
            && self.ops.iter().all(|op| match op {
                OpCode::GetGlobal(name_idx, _) => self.const_sym(*name_idx) == topic,
                OpCode::GetUpvalue { .. }
                | OpCode::IndexUpvalue { .. }
                | OpCode::KeyUpvalue { .. }
                | OpCode::KeyUpvalueAt { .. } => true,
                // An argument's source name is looked up in the frame
                // (`is rw` writeback), which reaches the capture.
                OpCode::CallMethod {
                    arg_sources_idx: Some(_),
                    ..
                }
                | OpCode::CallMethodMut {
                    arg_sources_idx: Some(_),
                    ..
                } => false,
                op => self.op_reads_no_name(op),
            })
    }

    /// A block that reads a topic it does not declare shares its creator's
    /// (`Interpreter::topic_container_cell`).
    // Cost: O(l), l = locals.
    pub fn reads_outer_topic(&self) -> bool {
        self.reads_topic && !self.locals_sym.contains(&crate::symbol::wk::topic())
    }

    // Cost: O(o + l), o = ops, l = locals.
    fn compute_capture_free_closure(&self) -> bool {
        self.free_var_syms.is_empty()
            && self.upvalue_syms.is_empty()
            && !self.reads_outer_topic()
            && self.names_nothing_by_flag()
            && self.ops.iter().all(|op| self.op_reads_no_name(op))
    }

    /// No flag of the chunk says that it reaches a name by a route its ops do
    /// not show.
    // Cost: O(1).
    fn names_nothing_by_flag(&self) -> bool {
        !(self.is_routine
            || self.needs_reflective_capture
            || self.static_name_lookup
            || self.uses_routine_state
            || self.reads_routine_magical
            || self.is_supply_block_body
            || !self.closure_compiled_codes.is_empty()
            || !self.lexsub_refs.is_empty()
            || !self.state_locals.is_empty()
            || !self.outer_ref_names.is_empty())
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
            | OpCode::NativeIntArithmetic { .. }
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
            | OpCode::IsSlip
            | OpCode::BoolCoerce
            | OpCode::NumCoerce
            | OpCode::StrCoerce
            | OpCode::MakePair
            | OpCode::ContainerizePair
            | OpCode::Dup
            | OpCode::ReplaceBelow(_)
            | OpCode::ReverseTop(_)
            | OpCode::Pop
            | OpCode::Jump(_)
            | OpCode::JumpIfFalse(_)
            | OpCode::JumpIfTrue(_)
            | OpCode::JumpIfNotNil(_)
            | OpCode::CallDefined
            | OpCode::StrictEq
            | OpCode::StrictNe
            | OpCode::StringConcat(_)
            | OpCode::GetLocalDeferred(_)
            | OpCode::Index { .. }
            | OpCode::IndexTailElem { .. }
            | OpCode::StrEqLocalConst { .. }
            | OpCode::StrCmpLocals { .. }
            | OpCode::MakeArray(_) => true,
            // `%x<k>:exists`, negated or not. The forms that delete write the
            // container, and the others take an argument or a second adverb.
            OpCode::ExistsIndexAdv(flags) => {
                flags & (super::EXISTS_THEN_DELETE | 0xF0 | 0b110) == 0
            }
            // Ask the import sets of the chunk's own chain, not the env; the
            // operator after them answers for itself.
            OpCode::LexImportBuiltinOp { .. } | OpCode::LexImportInfix { .. } => true,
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
