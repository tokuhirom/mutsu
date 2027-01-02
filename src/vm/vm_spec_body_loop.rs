//! `for ^$n -> $i { ... }` in a compiled body (ADR-22739 S3): the loop runs
//! in the body as a counter, and a frame continues it mid-iteration through
//! the for-loop resume state its own loop op already reads (D4).
//!
//! `for %h.keys -> $k { ... }` (`CallMethod keys; ForLoop`) runs the same
//! way over the Hash's keys, taken once when the loop starts as the frame's
//! loop takes them from the `Seq` (`mappy_snapshot`); a frame continues it
//! through `ForLoopResumeState::List`.
//!
//! `for $a .. $b -> $i`, `for @l -> $x` (or `-> @x`) and `for @l.kv -> $i, $x`
//! are the same loop over other sources (`LoopSource`). An Array is read in
//! place, so the frame continues it through `ForLoopResumeState::List::live`.
//!
//! The compiled form of `UptoRange; ForLoop(spec); <body>; RestoreForParam`
//! is `ForStart; <body>; ForNext`. `ForStart` takes the range's end (an
//! `Int`) and binds the parameter's local to 0, or jumps past the loop when
//! the range is empty; `ForNext` steps the counter and jumps back to the
//! body's first op, or falls through. A frame that continues the body inside
//! the loop (`spec_resume`) gets `ForLoopResumeState::IntRange` with the
//! counter and the body ip, and runs from the `ForLoop` op, which resumes
//! the iteration where the body stopped: the parameter's env binding, the
//! readonly marks and the loop-control handler are the loop op's own.

use super::vm_method_frame_plan::LocalInit;
use super::*;

/// The local slots op `op` names.
// Cost: O(1).
pub(super) fn named_slots(op: &OpCode) -> [Option<u32>; 2] {
    match op {
        OpCode::GetLocal(s)
        | OpCode::SetLocal(s)
        | OpCode::PostIncrement(_, Some(s))
        | OpCode::PreIncrement(_, Some(s))
        | OpCode::PostDecrement(_, Some(s))
        | OpCode::PreDecrement(_, Some(s))
        | OpCode::StrEqLocalConst { slot: s, .. } => [Some(*s), None],
        OpCode::StrCmpLocals { left, right, .. } => [Some(*left), Some(*right)],
        _ => [None, None],
    }
}

/// The most loops one compiled body holds.
pub(super) const MAX_SPEC_LOOPS: usize = 8;

/// One loop of a compiled body.
#[derive(Debug, Clone, Copy)]
pub(crate) struct SpecLoop {
    /// The `ForLoop` op's ip in the body code.
    pub(super) loop_ip: u32,
    /// The body code's ip the loop's body ends at.
    pub(super) body_end: u32,
    /// Where an iteration that `next` ends goes on: the step of a
    /// `loop (...; ...; $i++)`, else `body_end`; and that op here.
    pub(super) step: u32,
    pub(super) step_op: u16,
    /// The run-local index of the (first) parameter's local, and the
    /// parameters with an `@` sigil, by bit.
    pub(super) param: u8,
    pub(super) arrays: u8,
    /// Whether the op at `body_end` is the loop's own `RestoreForParam`
    /// (else it is the first op after the loop).
    pub(super) restore: bool,
    /// The value-stack depth the loop runs above.
    pub(super) depth: u8,
    /// The compiled op its body starts at, and its `ForNext`.
    pub(super) first: u16,
    pub(super) next: u16,
    /// What the loop runs over.
    pub(super) source: LoopSource,
    /// The parameter's local holds the element's container (`topic_key`): the
    /// name and the slot of the Array variable the loop runs over.
    pub(super) cell: Option<(Symbol, Option<u32>)>,
    /// The frame's loop binds its `$_` by name as well (`LoopShape::named`).
    pub(super) named: bool,
    /// The loop whose body this one is in.
    pub(super) outer: Option<u8>,
}

/// What a compiled loop runs over.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum LoopSource {
    /// `^$n`: a counter.
    Upto,
    /// `$a .. $b` or `$a ..^ $b` over Ints: a counter.
    Span { inclusive: bool },
    /// `%h.keys`: the Hash's keys.
    Keys,
    /// `%h.keys.sort`: the Hash's keys, sorted.
    SortedKeys,
    /// `@l.reverse`: a plain List's or Array's values, last first.
    Reversed,
    /// `@l`: a plain List or Array read in place, one element when its
    /// iteration comes, as the frame's loop reads it (`ForItemIter::Live`).
    Array,
    /// `@l.kv` or `%h.kv`: a plain List's or Array's indices and values, a
    /// Hash's keys and values.
    Kv,
    /// `@l.sort`: a plain List's or Array's numbers or strings, in order.
    Sorted,
    /// `%h.values` or `@l.values`.
    Values,
    /// `while COND { ... }`, or `loop { ... }`, whose condition is a `True`:
    /// no items; the condition's ops end at the body code's ip `cond_end`. The counter is the number of finished iterations.
    While { cond_end: u32 },
}

impl LoopSource {
    /// The loop counts, over no items.
    // Cost: O(1).
    pub(super) fn counts(self) -> bool {
        matches!(self, LoopSource::Upto | LoopSource::Span { .. })
    }

    /// The operands `ForStart` takes.
    // Cost: O(1).
    pub(super) fn takes(self) -> u8 {
        match self {
            LoopSource::While { .. } => 0,
            LoopSource::Span { .. } => 2,
            _ => 1,
        }
    }
}

/// A loop of a body, as its ops spell it (`for_loop_shape`).
pub(super) struct LoopShape {
    /// The first parameter's local; a second one's is right after it.
    pub(super) param: u32,
    pub(super) params: u32,
    /// The parameters with an `@` sigil, by bit.
    pub(super) arrays: u8,
    /// The body code's ip the loop's body ends at.
    pub(super) end: usize,
    /// The op at `end` is the loop's own `RestoreForParam`.
    pub(super) restore: bool,
    pub(super) loop_at: usize,
    pub(super) source: LoopSource,
    /// The parameter is `$_`, the container of the Array's element, which
    /// the body may hand to a callee: the Array's variable.
    pub(super) cell: Option<(Symbol, Option<u32>)>,
    /// The parameter is the `$_` of a range's loop, which the body reads from
    /// its slot alone while the frame's loop binds it by name as well
    /// (`for_topic_mirror`): what runs here must not look for it by name.
    pub(super) named: bool,
}

/// The method the loop's source calls on the value on top of the stack.
// Cost: O(1).
fn source_method(body: &CompiledCode, op: &OpCode) -> Option<LoopSource> {
    let (OpCode::CallMethod {
        name_idx,
        arity: 0,
        modifier_idx: None,
        quoted: false,
        arg_sources_idx: None,
    }
    | OpCode::CallMethodMut {
        name_idx,
        arity: 0,
        modifier_idx: None,
        quoted: false,
        arg_sources_idx: None,
        named_spec_idx: None,
        ..
    }) = op
    else {
        return None;
    };
    match body.const_sym(*name_idx) {
        m if m == crate::sym!("keys") => Some(LoopSource::Keys),
        m if m == crate::sym!("reverse") => Some(LoopSource::Reversed),
        m if m == crate::sym!("kv") => Some(LoopSource::Kv),
        m if m == crate::sym!("sort") => Some(LoopSource::Sorted),
        m if m == crate::sym!("values") => Some(LoopSource::Values),
        _ => None,
    }
}

/// The `ForLoop` at or after op `at` of a body, when op `at` makes one of the
/// sources a compiled body runs over (`LoopSource`), and the loop binds its
/// plain parameters in their locals and nothing else.
// Cost: O(1).
pub(super) fn for_loop_shape(body: &CompiledCode, at: usize) -> Option<LoopShape> {
    let (source, loop_at) = match body.ops.get(at)? {
        OpCode::UptoRange => (LoopSource::Upto, at + 1),
        OpCode::MakeRange => (LoopSource::Span { inclusive: true }, at + 1),
        OpCode::MakeRangeExcl => (LoopSource::Span { inclusive: false }, at + 1),
        // `for @a`: the tag names the loop's source, for a parameter that
        // writes back to its elements; the shape below has none.
        OpCode::TagContainerRef(..) => (LoopSource::Array, at + 1),
        // An Array's elements are read for their containers as they are.
        OpCode::HeldCells(crate::opcode::HeldCells::Buf)
            if matches!(body.ops.get(at + 1), Some(OpCode::TagContainerRef(..))) =>
        {
            (LoopSource::Array, at + 2)
        }
        // `for self.rows($x) -> @r`: the Array or List a call answered.
        OpCode::ForLoop(_) => (LoopSource::Array, at),
        op => {
            // The mark asks the call for the elements' containers, which the
            // loop's items are anyway.
            let at = match op {
                OpCode::MarkAccessorRefContext | OpCode::MarkValuesReadContext => at + 1,
                _ => at,
            };
            let source = source_method(body, body.ops.get(at)?)?;
            let tagged = match body.ops.get(at + 1) {
                Some(OpCode::TagContainerRefReversed(..)) => source == LoopSource::Reversed,
                Some(OpCode::TagContainerRef(..)) => matches!(
                    source,
                    LoopSource::Kv | LoopSource::Sorted | LoopSource::Values
                ),
                _ => false,
            };
            match body.ops.get(at + 1) {
                Some(OpCode::CallMethod {
                    name_idx,
                    arity: 0,
                    modifier_idx: None,
                    quoted: false,
                    arg_sources_idx: None,
                }) if source == LoopSource::Keys
                    && body.const_sym(*name_idx) == crate::sym!("sort") =>
                {
                    (LoopSource::SortedKeys, at + 2)
                }
                _ => (source, at + 1 + usize::from(tagged)),
            }
        }
    };
    let Some(OpCode::ForLoop(spec)) = body.ops.get(loop_at) else {
        return None;
    };
    let end = spec.body_end as usize;
    let array = source == LoopSource::Array;
    // `for @l { ... $_ ... }` whose topic lives in a slot of its own, which
    // the body only reads: a parameter like any other.
    // Or one the body reads and passes on, over the elements' containers.
    let cell = match body.ops.get(loop_at.max(1) - 1) {
        Some(OpCode::TagContainerRef(name, slot))
            if spec.topic_slot_alias && array && loop_at > at =>
        {
            Some((body.const_sym(*name), *slot))
        }
        _ => None,
    };
    let named = source.counts()
        && spec.topic_local.is_some_and(|slot| {
            let name = body.locals.get(slot as usize);
            name.is_some_and(|name| *name == *crate::symbol::wk::loop_topic().as_str())
        })
        && !spec.topic_slot_only;
    let topic = (spec.topic_local).filter(|_| spec.topic_slot_only || named || cell.is_some());
    let simple = spec.topic_local == topic
        && (cell.is_some() || !spec.topic_slot_alias)
        && spec.chunk_local.is_none()
        // The variable a `for $l.kv` reads its list from, which only a
        // parameter that writes back would need.
        && (array
            || matches!(source, LoopSource::Kv | LoopSource::Sorted | LoopSource::Values)
            || spec.source_container_local.is_none())
        && spec.block_callable_local.is_none()
        && spec.label.is_none()
        && !spec.collect
        && !spec.threaded
        && !spec.is_rw
        && !spec.do_writeback
        && spec.rw_param_names.is_empty()
        && !spec.kv_mode
        && spec.source_var_names.is_empty()
        && !spec.zero_positional_params
        && !spec.fatal_items
        && spec.param_type_constraint.is_none()
        && !spec.loop_var_wraps_element
        && (!spec.values_mode || source == LoopSource::Values)
        && !spec.scalar_list_source
        && (array || spec.single_array_source.is_none())
        && !spec.body_declares_routines
        && !spec.param_sigilless
        && !spec.param_raw
        && body.state_locals.is_empty();
    if !simple {
        return None;
    }
    let restore = matches!(body.ops.get(end), Some(OpCode::RestoreForParam));
    if source == LoopSource::Kv {
        // `-> $i, $x`, both bound in their slots, with no prefix.
        let base = spec.multi_param_slot_base?;
        let ok = spec.autothread_params == 0
            && spec.param_idx.is_none()
            && spec.arity == 2
            && spec.multi_param_names.len() == 2
            && spec
                .multi_param_type_constraints
                .iter()
                .all(Option::is_none)
            && spec.multi_param_names[0].starts_with(is_scalar_name_start);
        return ok.then_some(LoopShape {
            param: base,
            params: 2,
            arrays: u8::from(spec.multi_param_names[1].starts_with('@')) << 1,
            end,
            restore: false,
            loop_at,
            source,
            cell: None,
            named: false,
        });
    }
    if topic.is_some() && spec.param_idx.is_none() && spec.param_local.is_none() {
        return (!restore && spec.arity == 1 && spec.autothread_params == 0).then_some(LoopShape {
            param: topic?,
            params: 1,
            arrays: 0,
            end,
            restore: false,
            loop_at,
            source,
            cell,
            named,
        });
    }
    if !restore
        || topic.is_some()
        || spec.param_idx.is_none()
        || spec.arity != 1
        || spec.multi_param_slot_base.is_some()
        || !spec.multi_param_names.is_empty()
    {
        return None;
    }
    let param = spec.param_local?;
    let name = body.locals.get(param as usize)?;
    let at_sigil = array && name.starts_with('@');
    // (An `@x` takes Arrays and Lists alone here, never a Junction.)
    if spec.autothread_params != 0 && !at_sigil {
        return None;
    }
    (at_sigil || name.starts_with(is_scalar_name_start)).then_some(LoopShape {
        param,
        params: 1,
        arrays: u8::from(at_sigil),
        end,
        restore: true,
        loop_at,
        source,
        cell: None,
        named: false,
    })
}

/// The ends of the condition and the body of the `WhileLoop` at op `at`, when
/// it is a plain statement: no label, no value, no topic of its own. A
/// `loop { ... }` is a `while True { ... }`, and a `loop (...; COND; $i++)` a
/// `while COND` whose body ends with the step, which starts at the last number.
// Cost: O(1).
pub(super) fn while_shape(body: &CompiledCode, at: usize) -> Option<(u32, usize, u32)> {
    match body.ops.get(at)? {
        OpCode::CStyleLoop {
            cond_end,
            step_start,
            body_end,
            label: None,
            collect: false,
        } if body.state_locals.is_empty()
            && *cond_end as usize > at + 1
            // A frame that continues a stopped step runs all of it, so it is
            // one op, which stops before it stores.
            && matches!(
                body.ops.get(*step_start as usize..*body_end as usize)?,
                [] | [
                    OpCode::PostIncrement(_, Some(_))
                        | OpCode::PreIncrement(_, Some(_))
                        | OpCode::PostDecrement(_, Some(_))
                        | OpCode::PreDecrement(_, Some(_)),
                    OpCode::Pop
                ]
            )
            && step_start >= cond_end
            && body_end > cond_end
            && (*body_end as usize) < body.ops.len() =>
        {
            Some((*cond_end, *body_end as usize, *step_start))
        }
        OpCode::WhileLoop {
            cond_end,
            body_end,
            label: None,
            collect: false,
            isolate_topic: false,
            ..
        } if body.state_locals.is_empty()
            && *cond_end as usize > at + 1
            && body_end > cond_end
            && (*body_end as usize) < body.ops.len() =>
        {
            Some((*cond_end, *body_end as usize, *body_end))
        }
        _ => None,
    }
}

/// The test that ends the condition of loop `l` with the stack at `depth`.
/// `None` for a condition that stores or leaves the body.
// Cost: O(n), n = the condition's ops.
pub(super) fn while_test(
    ops: &[super::vm_spec_body::SOp],
    loops: &[SpecLoop],
    l: usize,
    depth: usize,
) -> Option<super::vm_spec_body::SOp> {
    use super::vm_spec_body::SOp;
    let lp = loops.get(l)?;
    let cond = ops.get(usize::from(lp.first)..)?;
    let stores = cond.iter().any(|s| {
        matches!(
            s,
            SOp::LocalSet(_)
                | SOp::ConcatLocal { .. }
                | SOp::TempSet(_)
                | SOp::SeedSet { .. }
                | SOp::SlipRefill(_)
                | SOp::AttrStore(_)
                | SOp::AttrStep { .. }
                | SOp::AccessorElemStore { .. }
                | SOp::HashStore(_)
                | SOp::OwnElemStep { .. }
                | SOp::OwnDelete(_)
                | SOp::AttrElemStep { .. }
                | SOp::AttrDelete(_)
                | SOp::OwnPush { .. }
                | SOp::OwnElemStore(_)
                | SOp::CArrayStore(_)
                | SOp::Make { .. }
                | SOp::Accessor(..)
                | SOp::AggAccessor(..)
                | SOp::Deopt
                | SOp::Ret
        )
    });
    if stores || depth != usize::from(lp.depth) + 1 {
        return None;
    }
    Some(SOp::WhileTest(u8::try_from(l).ok()?))
}

/// Whether a local's name starting with `c` is a plain `$` variable's.
// Cost: O(1).
fn is_scalar_name_start(c: char) -> bool {
    c.is_alphabetic() || c == '_'
}

/// The `ForNext` that ends loop `l`, compiled at op `next` with the stack at
/// `depth`; `None` when its body leaves something on the stack.
// Cost: O(1).
pub(super) fn close_loop(
    loops: &mut [SpecLoop],
    l: usize,
    (depth, next): (usize, usize),
) -> Option<super::vm_spec_body::SOp> {
    let lp = loops.get_mut(l)?;
    if depth != usize::from(lp.depth) {
        return None;
    }
    lp.next = u16::try_from(next).ok()?;
    if lp.step == lp.body_end {
        lp.step_op = lp.next;
    }
    Some(super::vm_spec_body::SOp::ForNext {
        l: u8::try_from(l).ok()?,
        body: lp.first,
    })
}

/// The declared entry of a loop's first parameter (`params` of them from slot
/// `param`): the slot, or its `topic_key` in a loop over containers. `None`
/// when the frame plan seeds one with something a compiled body must know.
// Cost: O(p), p = parameters.
pub(super) fn loop_param_key(
    locals: &[LocalInit],
    (param, params): (u32, u32),
    cell: bool,
) -> Option<u32> {
    let ok = (param..param + params).all(|p| loop_param_local_ok(locals, p));
    ok.then_some(if cell { topic_key(param) } else { param })
}

/// Whether the parameter's local `slot` is one the frame plan seeds with
/// nothing a compiled body must know (it binds it each iteration).
// Cost: O(1).
fn loop_param_local_ok(locals: &[LocalInit], slot: u32) -> bool {
    matches!(
        locals.get(slot as usize),
        Some(LocalInit::Declared | LocalInit::Nil | LocalInit::Outer)
    )
}

/// Whether the `my $x` declared at body op `at` in local `slot` gets its value
/// before anything reads the slot. The same name declared in another branch
/// shares the slot, so `my $x = $x` must not see that branch's value.
// Cost: O(n), n = the ops of the initializer.
pub(super) fn stored_before_read(body: &CompiledCode, at: usize, slot: u32) -> bool {
    for op in body.ops.iter().skip(at + 1) {
        match op {
            OpCode::SetLocalDecl { slot: s, .. } if *s == slot => return true,
            OpCode::SetVarDynamic { .. } => return false,
            OpCode::GetLocalDeferred(s)
            | OpCode::GetLocalRaw(s)
            | OpCode::WrapVarRef { slot: s, .. }
                if *s == slot =>
            {
                return false;
            }
            OpCode::CallMethodMut {
                target_slot: Some(s),
                ..
            } if *s == slot => return false,
            _ if named_slots(op).contains(&Some(slot)) => return false,
            _ => {}
        }
    }
    false
}

/// The scalars and loop parameters a body declares, by the loop whose body is
/// their scope. A variable of the same name in a later loop has the same slot,
/// and takes it over once the loop that had it is finished.
#[derive(Default)]
pub(super) struct LoopScopes {
    declared: Vec<u32>,
    /// Per loop started, how many variables were in scope then.
    starts: Vec<usize>,
    /// The slots of finished loops.
    free: Vec<u32>,
}

impl LoopScopes {
    /// The next loop starts.
    // Cost: O(1).
    pub(super) fn start(&mut self) {
        self.starts.push(self.declared.len());
    }

    /// The variable of `slot` is declared here.
    // Cost: O(n), n = the free slots.
    pub(super) fn declare(&mut self, slot: u32) {
        self.declared.push(slot);
        self.free.retain(|s| *s != slot);
    }

    /// Whether the variable that had `slot` is out of scope.
    // Cost: O(n), n = the free slots.
    pub(super) fn is_free(&self, slot: u32) -> bool {
        self.free.contains(&slot)
    }

    /// Loop `l`, the innermost open one, ends: its variables go out of scope,
    /// its parameters no longer there to be readonly (`readonly`).
    // Cost: O(n * m), n = the loop's variables, m = the readonly ones.
    pub(super) fn end(&mut self, l: usize, readonly: &mut Vec<u32>) {
        let Some(start) = self.starts.get(l) else {
            return;
        };
        let own = self.declared.split_off(*start);
        readonly.retain(|slot| !own.contains(slot));
        self.free.extend(own);
    }
}

/// The entry of a body's declared slots for the topic `slot` of a loop over
/// containers (`LoopShape::cell`). It equals no slot, so an op that names the
/// slot does not take the container for a value: only a plain read
/// (`SOp::TopicCell`) is compiled.
// Cost: O(1).
pub(super) fn topic_key(slot: u32) -> u32 {
    slot | TOPIC_CELL
}

/// The frame's slot of a declared entry (`topic_key`, or one that stands for
/// no slot at all, `ERROR_SLOT` or `MATCH_SLOT`).
// Cost: O(1).
pub(super) fn frame_slot(declared: u32) -> u32 {
    match declared {
        super::vm_spec_try::ERROR_SLOT | super::vm_spec_match_truth::MATCH_SLOT => declared,
        _ => declared & !TOPIC_CELL,
    }
}

const TOPIC_CELL: u32 = 1 << 31;
