//! Which chunks touch the routine-owned implicits (`$/`, `$0`, `$<name>`,
//! `$!`): the compile-time facts behind `CompiledCode::uses_routine_state` /
//! `sets_routine_state` (ADR-12529 phase 3, the `$/` and `$!` families).

use crate::opcode::{CompiledCode, OpCode};
use crate::value::{Value, ValueView};

/// The methods that set their caller's `$/`, as rakudo's `Str.match`,
/// `Str.subst`, `Str.subst-mutate` and `Grammar.parse` / `.subparse` /
/// `.parsefile` do.
const MATCH_SETTING_METHODS: &[&str] = &[
    "match",
    "subst",
    "subst-mutate",
    "parse",
    "subparse",
    "parsefile",
];

/// Whether a string constant names a routine-owned variable (`/`, `0`,
/// `<name>`, `!`) or `make`, which reads and writes `$/`'s `.made`.
fn names_routine_state(name: &str) -> bool {
    name == "make" || crate::symbol::is_routine_scoped_implicit_var(name)
}

/// The methods of a string that set the caller's `$/` before 6.e.
const STRING_MATCH_METHODS: &[&str] = &["match", "subst", "subst-mutate"];

impl CompiledCode {
    /// Whether `op` calls a method that would set `$/` in a chunk where such a
    /// method leaves it alone: in 6.e, and behind a hyper operator in every
    /// revision.
    // Cost: O(1).
    pub(crate) fn sets_foreign_match_var(&self, op: &OpCode) -> bool {
        let sets = |idx: u32| {
            matches!(self.constants.get(idx as usize).map(Value::view),
                Some(ValueView::Str(s)) if STRING_MATCH_METHODS.contains(&s.as_str()))
        };
        match op {
            OpCode::HyperMethodCall { name_idx, .. } => sets(*name_idx),
            OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => {
                self.blocks_own_match_var && sets(*name_idx)
            }
            OpCode::CallMethodDynamic { .. } | OpCode::CallMethodDynamicMut { .. } => {
                self.blocks_own_match_var
            }
            _ => false,
        }
    }

    /// `(uses_routine_state, sets_routine_state)` for this chunk, see the fields.
    /// Reads are answered from the constant pool: every by-name read of `$/`
    /// or a capture view puts the name there, so the scan never misses one,
    /// and a stray literal spelled the same only costs a frame root.
    // Cost: O(ops + constants), once per chunk at finalization.
    pub fn scan_routine_state(&self) -> (bool, bool) {
        let sets = self.sets_routine_state_itself();
        (sets || self.reads_routine_state(), sets)
    }

    /// The write half of [`Self::scan_routine_state`].
    // Cost: O(ops).
    fn sets_routine_state_itself(&self) -> bool {
        let sets_match = |idx: u32| -> bool {
            matches!(self.constants.get(idx as usize).map(Value::view),
                Some(ValueView::Str(s)) if MATCH_SETTING_METHODS.contains(&s.as_str()))
        };
        // `$x ~~ $rx`: a variable may hold a regex. Only a block's match has
        // to reach the scope around it.
        let matches_variable = |ip: usize, rhs_end: u32| {
            !self.is_routine
                && rhs_end as usize == ip + 2
                && matches!(
                    self.ops.get(ip + 1),
                    Some(OpCode::GetLocal(_) | OpCode::GetUpvalue { .. } | OpCode::GetGlobal(..))
                )
        };
        self.ops.iter().enumerate().any(|(ip, op)| match op {
            OpCode::SmartMatchExpr {
                rhs_pure_regex,
                rhs_is_match_regex,
                rhs_end,
                ..
            } => *rhs_pure_regex || *rhs_is_match_regex || matches_variable(ip, *rhs_end),
            OpCode::Subst { .. } | OpCode::NonDestructiveSubst { .. } => true,
            // A `try` or `CATCH` sets `$!`.
            OpCode::TryCatch { .. } => true,
            OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => {
                sets_match(*name_idx)
            }
            _ => false,
        })
    }

    /// Whether this chunk, or a block nested in it, may read `$/`, a capture
    /// view or `$!`. A nested block that only sets them counts too. What
    /// reads them through a reflective name (`CALLER::`, an `EVAL`) is not
    /// told.
    // Cost: O(ops + constants).
    pub fn reads_routine_state(&self) -> bool {
        // A call's modifier (the `!` of `self!m`) is a constant of its own
        // (the compiler adds it unshared), never a variable name.
        let modifiers: Vec<u32> = self
            .ops
            .iter()
            .filter_map(|op| match op {
                OpCode::CallMethod { modifier_idx, .. }
                | OpCode::CallMethodMut { modifier_idx, .. }
                | OpCode::CallMethodDynamic { modifier_idx, .. }
                | OpCode::CallMethodDynamicMut { modifier_idx, .. }
                | OpCode::HyperMethodCall { modifier_idx, .. }
                | OpCode::HyperMethodCallDynamic { modifier_idx, .. }
                | OpCode::InfixFunc { modifier_idx, .. } => *modifier_idx,
                _ => None,
            })
            .collect();
        let reads = !self.reads_no_names()
            && self
                .constants
                .iter()
                .enumerate()
                .any(|(i, c)| match c.view() {
                    ValueView::Str(s) => {
                        names_routine_state(s.as_str()) && !modifiers.contains(&(i as u32))
                    }
                    _ => false,
                });
        // A block nested in this one shares this one's `$/` and `$!`, so its
        // use is this chunk's too (a nested routine owns its own).
        let nested = self
            .closure_compiled_codes
            .iter()
            .any(|c| c.uses_routine_state && !c.is_routine);
        reads || nested
    }

    /// Whether this routine's own `$/` stays unread: no op of it or of a
    /// block in it names `$/` or a capture view, no local is one, and it
    /// holds no `EVAL`. The caller asks the process flags about readers in
    /// other frames (`CALLER::`, `callframe`).
    // Cost: O(ops + constants + locals).
    pub fn leaves_match_unread(&self) -> bool {
        self.is_routine
            && !self.needs_reflective_capture
            && !self
                .locals
                .iter()
                .any(|name| names_routine_state(name.as_str()))
            && !self.reads_routine_state()
    }

    /// Whether this routine's `$/` is set only by the regex literals it
    /// matches and read only by its own ops: no block in it touches `$/`, no
    /// method or function it calls sets or reads its caller's, no local is
    /// one, and it holds no `EVAL`. As for [`Self::leaves_match_unread`], the
    /// caller asks the process flags about readers in other frames.
    // Cost: O(ops + constants + locals + nested blocks).
    pub fn owns_match_reads(&self) -> bool {
        let touches = |c: &Value| {
            matches!(c.view(), ValueView::Str(s)
                if s.as_str() == "make" || MATCH_SETTING_METHODS.contains(&s.as_str()))
        };
        self.is_routine
            && !self.needs_reflective_capture
            && !self
                .locals
                .iter()
                .any(|name| names_routine_state(name.as_str()))
            && !self.constants.iter().any(touches)
            && !self
                .closure_compiled_codes
                .iter()
                .any(|c| c.uses_routine_state && !c.is_routine)
            && !self.ops.iter().any(|op| {
                matches!(
                    op,
                    OpCode::Subst { .. }
                        | OpCode::NonDestructiveSubst { .. }
                        | OpCode::CallMethodDynamic { .. }
                        | OpCode::CallMethodDynamicMut { .. }
                )
            })
    }

    /// Whether no op of this chunk reads a variable by name: every op is a
    /// constant, slot, operator, jump or method-call op that names nothing
    /// but a method, and no local slot is a routine-owned variable. Then a
    /// string constant spelled like one (the literal `"0"` in `$!text ne
    /// "0"`) is only a value, and the constant-pool scan does not apply.
    // Cost: O(ops + locals).
    fn reads_no_names(&self) -> bool {
        self.locals
            .iter()
            .all(|name| !names_routine_state(name.as_str()))
            && self.ops.iter().all(|op| match op {
                OpCode::LoadConst(_)
                | OpCode::LoadNil
                | OpCode::LoadTrue
                | OpCode::LoadFalse
                | OpCode::GetLocal(_)
                | OpCode::Add
                | OpCode::Sub
                | OpCode::Mul
                | OpCode::Div
                | OpCode::Pow
                | OpCode::NativeIntArithmetic { .. }
                | OpCode::Mod
                | OpCode::IntDiv
                | OpCode::Negate
                | OpCode::NumEq
                | OpCode::NumNe
                | OpCode::NumLt
                | OpCode::NumLe
                | OpCode::NumGt
                | OpCode::NumGe
                | OpCode::StrEq
                | OpCode::StrNe
                | OpCode::Concat
                | OpCode::Itemize
                | OpCode::ItemizeArg
                | OpCode::DerefContainer
                | OpCode::DerefResult
                | OpCode::ContainerizePair
                | OpCode::Return
                | OpCode::Not
                | OpCode::IsSlip
                | OpCode::Dup
                | OpCode::ReplaceBelow(_)
                | OpCode::ReverseTop(_)
                | OpCode::Pop
                | OpCode::BoolCoerce
                // Its left side is on the stack; a literal's `$0` is its own.
                | OpCode::SmartMatchExpr {
                    rhs_pure_regex: true,
                    ..
                }
                | OpCode::JumpIfFalse(_)
                | OpCode::JumpIfTrue(_)
                | OpCode::Jump(_) => true,
                OpCode::LoadRegexClosure { captures, .. } => captures.is_empty(),
                // Names only its method.
                OpCode::CallMethod {
                    modifier_idx: None,
                    arg_sources_idx: None,
                    ..
                } => true,
                // On a slot, not on a variable found by name.
                OpCode::CallMethodMut {
                    target_slot: Some(_),
                    modifier_idx: None,
                    arg_sources_idx: None,
                    named_spec_idx: None,
                    ..
                } => true,
                _ => false,
            })
    }
}
