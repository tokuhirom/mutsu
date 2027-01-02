//! Whether a closure body can run through the light closure call (#8335,
//! `vm/vm_closure_light_call.rs`), settled once per code object from its
//! bytecode alone.

use crate::ast::RoutineDeclarator;
use crate::compiled_operator::MetaKind;
use crate::light_closure_loops::slot_only_loop_variable;
use crate::light_closure_methods::{
    LightMethodSite, captured_aggregate, captured_arg_sources, frame_free_builtin,
    light_method_site, names_own_argument, topic_read_after_method,
};
use crate::light_closure_topic::{TopicArg, topic_call_args, topic_read_after_effect};
use crate::opcode::frame_needs::FrameNeeds;
use crate::opcode::{
    CompiledCode, DeclReset, ENV_FREE_DECL_ARRAY, ENV_FREE_DECL_HASH, ENV_FREE_DECL_LEAN_TERM,
    ENV_FREE_DECL_OK, FrameLexicalRef, OpCode, RwArgCallee, STASH_KEY_SLOT,
};
use crate::symbol::Symbol;
use crate::value::ValueView;

/// The body features the light closure call does not provide. A read of `$_`
/// is decided apart: it may be the closure's own parameter.
const LIGHT_CLOSURE_REFUSES: FrameNeeds = FrameNeeds::NONE
    .with(FrameNeeds::NAME_LOOKUP)
    .with(FrameNeeds::CALL_CAPTURE)
    .with(FrameNeeds::TOPIC_WRITE)
    .with(FrameNeeds::ROUTINE_STATE);

/// A closure body the light call can run, and what the call must supply.
#[derive(Debug, Clone)]
pub struct LightClosureShape {
    /// The upvalue indices the body reads. Each must be a captured cell or
    /// value of the closure being called; a missing one is read by name on
    /// the untyped entry.
    pub upvalues: Box<[u32]>,
    /// The body carries `OpCode::LexImportBuiltinOp` prefixes: every built-in
    /// operator in a unit with a `use` does (ADR-8751 stage 2). Such a prefix
    /// does nothing while no import set in the process binds an operator, so
    /// the light call admits the body only then
    /// (`Interpreter::closure_light_admits`).
    pub lex_import_ops: bool,
    /// The frame-lexical routines (ADR-0113) the body calls by bare name or
    /// names as an rw-argument callee. Such a call resolves at compile time,
    /// with no name lookup, only while this interpreter has derived the
    /// routine and no wrapper intercepts its name; the light call checks both
    /// per call (ADR-19693 D4, the call slice of stage 6).
    pub lexical_calls: Box<[FrameLexicalRef]>,
    /// The local slots a `GetLocalDeferred` reads. Bound to the `Any` type
    /// object, such a read boxes the slot into a cell by name, so the light
    /// call declines that argument.
    pub deferred_slots: u64,
    /// The `GetBareWord` sites (their name constants) the body reads: a
    /// plain name (`Less`, `Order::Less`, `Int`), whose memoized answer the
    /// light call checks per call is the same in every env
    /// (`Interpreter::bare_word_memo_env_free`).
    pub bare_words: Box<[u32]>,
    /// The upvalue indices of the `&name` code values the body calls
    /// (`CallOnCodeVar` on a captured binding), with their name constants. Each must hold a code value
    /// the call reaches by index alone: not a `multi` family's dispatcher,
    /// which the call re-resolves by name (`family_dispatcher_is_current`).
    pub code_var_upvalues: Box<[(u32, u32)]>,
    /// The 0-argument method calls on a parameter (`$^a.tail`), as
    /// `(slot, ip)` of the `CallMethodMut` right after the parameter's
    /// `GetLocal`. The general call path reads and writes the receiver's
    /// variable by name, so the light call gives the body an env tier unless
    /// the site's memoized pure row answers each for that argument
    /// (`Interpreter::light_method_rows_answer`).
    pub param_method_sites: Box<[(u32, u32)]>,
    /// The body makes other method calls, or names a captured `@` or `%`
    /// variable, for which it always needs that tier.
    pub needs_names: bool,
    /// The captured variables that are the receivers of such calls, and those
    /// whose elements the body names or stores. Each must be captured as a
    /// shared cell: a method or a store may rebind the variable, and a rebound
    /// value would have to be copied back.
    pub captured_receivers: Box<[Symbol]>,
    /// The body is a block's whose topic is read after a method call.
    pub topic_read_after_method: bool,
    /// The calls a block hands its topic to (`topic_call_args`).
    pub topic_args: Box<[TopicArg]>,
    /// The body is a block's whose topic is read after something that may have
    /// written the variable it is (`topic_read_after_effect`).
    pub topic_read_after_effect: bool,
    /// The leading local slots, one per parameter. The slots after them are
    /// the `my` variables the body declares and its loops' own.
    pub params: u32,
    /// The one parameter is a block's implicit topic in a slot
    /// (`CompiledCode::derive_topic_param_code`), which the closure's
    /// signature does not name.
    pub topic_param: bool,
    /// The slot of the first parameter: 0, or that of a topic held in a slot,
    /// which comes after the body's own.
    pub first_param: u32,
    /// The body calls a routine by name. The name is resolved, and an
    /// argument's container found, through the frame's env, so the light call
    /// gives the body an env tier that reads the closure's capture ahead of
    /// its callers.
    pub named_calls: bool,
    /// The captured variables the body hands to such a call as containers.
    pub sourced_captures: Box<[Symbol]>,
    /// The captured `$` variables the body reads or writes by name: one it
    /// hands out as its value (`{ $x }`), and one it assigns. The light call
    /// makes each an entry of the frame's env tier.
    pub named_captures: Box<[Symbol]>,
    /// The body reads the enclosing method's `self`, which the frame record the
    /// closure carries must hold (ADR-14843: no env does).
    pub reads_self: bool,
    /// The body boxes a variable of its own under its name, which must not
    /// land in the caller's env.
    pub boxes_slots: bool,
    /// The `WrapVarRef`s whose variable is an element of a list literal and
    /// whose container the call has at hand, ascending (`light_list_items`).
    pub list_items: Box<[u32]>,
    /// The upvalues among them, which have to be shared cells.
    pub list_upvalues: Box<[u32]>,
    /// The topic held in a slot is among them.
    pub lists_topic: bool,
    /// Whether the body's value is its topic's container (`{ $n++; $_ }`),
    /// which then counts as `lists_topic`.
    pub answers_topic: bool,
    /// The last parameter, when it is a `|c`, serves for its elements' values
    /// alone (`param_capture_shape`).
    pub computes_with_capture: bool,
    /// The plain `\a` parameters the body only computes with. The light call
    /// binds no other `\a`.
    pub value_params: crate::param_capture_shape::ValueParams,
    /// The parameter slots the body stores into, one bit each. Each must be
    /// an `is copy` parameter's.
    pub written_params: u64,
    /// The body makes closures, which capture the frame's env.
    pub makes_closures: bool,
    /// Those of [`Self::named_captures`] the body writes. Each must be
    /// captured as a shared cell, so the store reaches the variable itself
    /// and nothing has to be copied back.
    pub written_captures: Box<[Symbol]>,
    /// The body is neither a pointy block's nor a WhateverCode's. The light
    /// call runs it only for a bare block called with no argument, whose `$_`
    /// (which the body does not mention) stays the enclosing one.
    pub bare: bool,
    /// The body is a routine's: `return` ends the call, and its frame owns
    /// `$_`, `$/` and `$!` (`vm/vm_closure_light_routine.rs`).
    pub routine: bool,
}

/// A name whose call needs more of the frame than a routine lookup: a
/// built-in, which may act on the frame that calls it (`fail`, `EVAL`,
/// `callframe`) unless it is one of [`frame_free_builtin`], or a qualified or
/// dynamic one.
// Cost: O(|name|).
fn plain_routine_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && !name.contains([':', '*'])
        && (frame_free_builtin(name)
            || !(mutsu_syntax::builtin_functions::is_builtin_function(name)
                || mutsu_syntax::core_routine_names::is_core_routine(name)))
}

/// Whether `name` is a `state` variable of `cc`.
// Cost: O(s), s = `state` variables of `cc`.
fn names_state(cc: &CompiledCode, name: Symbol) -> bool {
    cc.state_locals
        .iter()
        .any(|(slot, _)| cc.local_sym(*slot) == Some(name))
}

/// The slot of the `state` variable `key` names, when the frame reads and
/// writes it by that slot alone. A `$x` that is mirrored by name may be written
/// there (`s///`); the ops the shape admits on an `@x` or `%x` all name its slot.
// Cost: O(s), s = `state` variables of `cc`.
fn state_slot(cc: &CompiledCode, key: Symbol) -> Option<u32> {
    let (slot, _) = cc.state_locals.iter().find(|(_, k)| *k == key)?;
    let name = cc.locals.get(*slot)?;
    let by_slot =
        name.starts_with(['@', '%']) || !cc.needs_env_sync.get(*slot).copied().unwrap_or(false);
    by_slot.then_some(*slot as u32)
}

/// The slot the op at `ip` stores into, or names on the way to a store by the
/// op after it, for the scalar stores a light body may make.
// Cost: O(1).
fn param_store(cc: &CompiledCode, ip: usize) -> Option<u32> {
    let (name_idx, slot) = match &cc.ops[ip] {
        OpCode::PostIncrement(name_idx, Some(slot))
        | OpCode::PostDecrement(name_idx, Some(slot))
        | OpCode::PreIncrement(name_idx, Some(slot))
        | OpCode::PreDecrement(name_idx, Some(slot)) => (*name_idx, *slot),
        OpCode::CheckReadOnly(name_idx) | OpCode::CheckReadOnlyModify(name_idx) => {
            let Some(OpCode::SetLocal(slot)) = cc.ops.get(ip + 1) else {
                return None;
            };
            (*name_idx, *slot)
        }
        OpCode::SetLocal(slot) | OpCode::GetLocalMetaAssign { slot, .. } => {
            let plain = cc
                .local_sym(*slot as usize)
                .is_some_and(|name| name.with_str(plain_scalar_name));
            return plain.then_some(*slot);
        }
        _ => return None,
    };
    (names_slot(cc, name_idx, slot) && cc.const_sym(name_idx).with_str(plain_scalar_name))
        .then_some(slot)
}

impl LightClosureShape {
    /// Whether the body declares a `my`. Such a body needs an env tier of its
    /// own: a declaration clears what the names around it hold under its
    /// name, which without one would be the caller's variable.
    // Cost: O(1).
    #[inline]
    pub fn declares(&self, cc: &CompiledCode) -> bool {
        self.params as usize != cc.locals.len()
    }

    /// Which argument the slot `slot` holds, `None` for one of the body's own.
    // Cost: O(1).
    #[inline]
    pub fn arg_of_slot(&self, slot: u32) -> Option<usize> {
        let arg = slot.checked_sub(self.first_param)?;
        (arg < self.params).then_some(arg as usize)
    }

    /// Whether the body resolves names in the closure's capture, for which the
    /// light call gives it an env tier of its own over that capture.
    // Cost: O(1).
    #[inline]
    pub fn uses_capture_env(&self) -> bool {
        self.named_calls || self.reads_self || !self.named_captures.is_empty()
    }

    /// The shape of `cc`'s body, or `None` when the light call cannot run it.
    // Cost: O(n + l + a), n = ops, l = locals, a = the call sites' argument
    // descriptors.
    pub fn of(cc: &CompiledCode) -> Option<Self> {
        // A WhateverCode's single `*` is its topic parameter `_`, so its body
        // reads `$_` -- through that parameter's slot, which is the read the
        // local check below admits. Any other `$_` read reaches a name.
        // So does a block's topic-in-a-slot twin (`derive_topic_param_code`).
        let topic_param = cc.is_topic_param_code();
        let topic_is_param =
            topic_param || (cc.is_whatever_code && cc.locals.iter().any(|l| l == "_"));
        // `has_calls` and `has_env_writes` are not refused here: a call op
        // sets both (its callee may write the frame's env by name), and the op
        // scan below admits only the call ops whose callee and arguments reach
        // no name of this frame, and none of the other ops that set
        // `has_env_writes`.
        let routine = cc.is_routine;
        let bare = !(cc.is_pointy_block || cc.is_whatever_code || routine);
        if (routine && (cc.is_pointy_block || topic_is_param))
            || cc.is_supply_block_body
            || cc.frame_needs().any_of(LIGHT_CLOSURE_REFUSES)
            // A callee's `CALLER::UNIT::` reaches the EVAL unit through such a
            // closure's frame, which the light call does not open
            // (ADR-12529 amendment A1 (c)).
            || cc.eval_mainline_closure
            || cc.reads_args_array
            || cc.reads_args_hash
            || (cc.reads_topic && !topic_is_param && names_own_topic(cc))
            || cc.locals.len() > 64
        {
            return None;
        }
        // Every local is a parameter (checked per call against the signature)
        // or a `my` variable the body declares, and every read of one is the
        // plain slot read.
        for (i, name) in cc.locals.iter().enumerate() {
            if name.is_empty()
                || name.starts_with('!')
                || !(cc.local_read_plain(i) || cc.local_read_plain_aggregate(i))
            {
                return None;
            }
        }
        let mut upvalues = Vec::new();
        let mut lex_import_ops = false;
        let mut lexical_calls = Vec::new();
        let mut deferred_slots = 0u64;
        let mut bare_words = Vec::new();
        let mut code_var_upvalues = Vec::new();
        let mut param_method_sites = Vec::new();
        let mut needs_names = false;
        let mut captured_receivers: Vec<Symbol> = Vec::new();
        let mut named_calls = false;
        let mut sourced_captures = Vec::new();
        let mut named_captures = Vec::new();
        let mut reads_self = false;
        let (mut wraps_slot, mut boxes_slots) = (false, false);
        let (mut list_items, mut list_upvalues) = (Vec::new(), Vec::new());
        let mut lists_topic = false;
        let mut answers_topic = false;
        let mut written_params = 0u64;
        let (mut makes_closures, mut named_decls) = (false, false);
        // Where the `given` blocks opened so far end.
        let mut given_end = 0usize;
        let mut written_captures = Vec::new();
        // The slots declared so far, those an op named while they were not,
        // and the furthest target of the forward jumps so far.
        let (mut declared, mut undeclared) = (0u64, 0u64);
        let mut jump_target = 0usize;
        // Where the loops opened so far end.
        let mut loop_end = 0usize;
        let mut lexical_call = |name_idx: u32| -> bool {
            match cc.lexical_routine_at(name_idx) {
                Some(r) => {
                    if !lexical_calls.contains(&r) {
                        lexical_calls.push(r);
                    }
                    true
                }
                None => false,
            }
        };
        for (ip, op) in cc.ops.iter().enumerate() {
            match op {
                OpCode::GetUpvalue { index, .. }
                | OpCode::GetUpvalueDeferred { index, .. }
                | OpCode::IndexUpvalue { index, .. }
                | OpCode::KeyUpvalue { index, .. }
                | OpCode::KeyUpvalueAt { index, .. } => upvalues.push(*index),
                OpCode::LexImportBuiltinOp { .. } => lex_import_ops = true,
                // In a unit that `use`s a module, the call or the operator at
                // `ip + 1` may be a routine an import bound, which the op finds
                // by its own chain. Otherwise that op runs as it is, and is
                // checked as it is here.
                OpCode::LexImportCall { .. } | OpCode::LexImportInfix { .. } => named_calls = true,
                OpCode::GetBareWord(idx, _) if cc.const_sym(*idx).with_str(plain_bare_word) => {
                    bare_words.push(*idx);
                }
                OpCode::GetLocal(idx) if (*idx as usize) < cc.locals.len() => {
                    undeclared |= (1u64 << idx) & !declared;
                }
                OpCode::GetLocalDeferred(idx)
                    if (*idx as usize) < cc.locals.len() && declared & (1u64 << idx) == 0 =>
                {
                    undeclared |= 1u64 << idx;
                    deferred_slots |= 1u64 << idx;
                }
                // `my $x`, when the slot is its only home. One a jump can pass
                // over leaves a slot nothing prepared, so it declines.
                OpCode::SetVarDynamic {
                    name_idx,
                    dynamic: false,
                    local_slot: Some(slot),
                    type_follows: false,
                    bind_declaration: false,
                    shadows_by_name: false,
                    reset: DeclReset::Fresh | DeclReset::SeedIfUnbound,
                } if ip >= jump_target
                    && cc.env_free_decl_static(*slot as usize)
                        & (ENV_FREE_DECL_OK | ENV_FREE_DECL_LEAN_TERM)
                        == ENV_FREE_DECL_OK
                    && names_slot(cc, *name_idx, *slot) =>
                {
                    declared |= 1u64 << slot;
                }
                // One a closure of the body captures, or `my &g`: it has a
                // home in the frame's tier as well, which such a body has.
                OpCode::SetVarDynamic {
                    name_idx,
                    dynamic: false,
                    local_slot: Some(slot),
                    type_follows: false,
                    bind_declaration: false,
                    reset: DeclReset::Fresh | DeclReset::SeedIfUnbound,
                    ..
                } if ip >= jump_target
                    && names_slot(cc, *name_idx, *slot)
                    && cc
                        .const_sym(*name_idx)
                        .with_str(|n| plain_scalar_name(n.strip_prefix('&').unwrap_or(n))) =>
                {
                    declared |= 1u64 << slot;
                    named_decls = true;
                }
                // `my @b` and `my %h`, whose only home is the slot too.
                OpCode::SetVarDynamic {
                    name_idx,
                    dynamic: false,
                    local_slot: Some(slot),
                    type_follows: false,
                    bind_declaration: false,
                    shadows_by_name: false,
                    reset: DeclReset::Keep,
                } if ip >= jump_target
                    && cc.env_free_decl_static(*slot as usize)
                        & (ENV_FREE_DECL_ARRAY | ENV_FREE_DECL_HASH)
                        != 0
                    && names_slot(cc, *name_idx, *slot) =>
                {
                    declared |= 1u64 << slot;
                    needs_names = true;
                }
                OpCode::SetVarDynamic {
                    name_idx,
                    dynamic: false,
                    local_slot: None,
                    type_follows: false,
                    bind_declaration: false,
                    shadows_by_name: false,
                    reset: DeclReset::Keep,
                } if names_state(cc, cc.const_sym(*name_idx)) => {}
                // `state $x`: the call loads the slot from the store at entry
                // and hands it back at exit, both by the slot.
                OpCode::StateVarInitGuard(key, init) => {
                    let slot = state_slot(cc, *key)?;
                    if !plain_scalar_name(&cc.locals[slot as usize]) {
                        needs_names = true;
                    }
                    declared |= 1u64 << slot;
                    jump_target = jump_target.max(*init as usize + 1);
                }
                OpCode::StateVarInit(slot, _) if slot_in(declared, *slot) => {}
                // An empty `state @x` or `state %x`.
                OpCode::MarkShapedDeclContext
                    if matches!(cc.ops.get(ip + 1), Some(OpCode::StateVarInit(..))) => {}
                // Element stores and pushes into one, or into the container an
                // `@x` or `%x` parameter shares.
                OpCode::IndexAssignLocal { slot, name_idx, .. }
                | OpCode::PostIncrementIndex(name_idx, Some(slot), _)
                | OpCode::PostDecrementIndex(name_idx, Some(slot), _)
                | OpCode::PreIncrementIndex(name_idx, Some(slot), _)
                | OpCode::PreDecrementIndex(name_idx, Some(slot), _)
                | OpCode::ArrayPush {
                    target_name_idx: name_idx,
                    target_slot: Some(slot),
                    ..
                } if (*slot as usize) < cc.locals.len()
                    && names_slot(cc, *name_idx, *slot)
                    && cc
                        .const_sym(*name_idx)
                        .with_str(|n| n.starts_with(['@', '%'])) =>
                {
                    needs_names = true;
                }
                OpCode::MakeHash(0) => {}
                // `given $x { when 1 { ... } default { ... } }` over a parameter
                // or a `my`. Its `$_` is a name in the frame's own tier.
                OpCode::TagContainerRef(name_idx, Some(slot))
                    if names_slot(cc, *name_idx, *slot)
                        && matches!(
                            cc.ops.get(ip + 1),
                            Some(OpCode::Given { .. } | OpCode::DoGivenExpr { .. })
                        ) => {}
                OpCode::Given {
                    body_end,
                    pointy_param_idx: None,
                    restore_outer_topic: false,
                    has_pointy_topic_binding: false,
                    topic_slot: None,
                    ..
                }
                | OpCode::DoGivenExpr {
                    body_end,
                    restore_outer_topic: false,
                    topic_slot: None,
                    ..
                } if !topic_param => {
                    needs_names = true;
                    given_end = given_end.max(*body_end as usize);
                }
                OpCode::When { .. } | OpCode::Default { .. } if ip < given_end => {}
                OpCode::GetGlobal(name_idx, _)
                    if ip < given_end && cc.const_sym(*name_idx).with_str(|n| n == "_") => {}
                // A closure made by the body captures the frame's tier, which
                // then answers lexicals as the full call's does. One with a
                // `state` keys it by a scope this frame does not open.
                OpCode::MakeLambda(_, Some(idx), _)
                | OpCode::MakeBlockClosure(_, Some(idx))
                | OpCode::MakeAnonSub(_, Some(idx), true)
                | OpCode::MakeAnonSubParams(
                    _,
                    Some(idx),
                    _,
                    _,
                    RoutineDeclarator::Block | RoutineDeclarator::PointyBlock,
                ) if !topic_param
                    && cc
                        .closure_compiled_codes
                        .get(*idx as usize)
                        .is_some_and(|inner| inner.state_locals.is_empty()) =>
                {
                    makes_closures = true;
                    needs_names = true;
                }
                // A store into a parameter's slot, which only an `is copy`
                // parameter takes.
                _ if let Some(slot) = param_store(cc, ip)
                    && !slot_in(declared, slot) =>
                {
                    undeclared |= 1u64 << slot;
                    written_params |= 1u64 << slot;
                }
                OpCode::SetLocalDecl { slot, .. } | OpCode::SetLocal(slot)
                    if slot_in(declared, *slot) => {}
                OpCode::CheckReadOnly(name_idx) | OpCode::CheckReadOnlyModify(name_idx)
                    if matches!(cc.ops.get(ip + 1), Some(OpCode::SetLocal(slot))
                        if slot_in(declared, *slot) && names_slot(cc, *name_idx, *slot)) => {}
                // `$x += 1` and `$x++` on a declared scalar.
                OpCode::GetLocalMetaAssign { slot, .. } if slot_in(declared, *slot) => {}
                OpCode::PostIncrement(name_idx, Some(slot))
                | OpCode::PostDecrement(name_idx, Some(slot))
                | OpCode::PreIncrement(name_idx, Some(slot))
                | OpCode::PreDecrement(name_idx, Some(slot))
                    if slot_in(declared, *slot) && names_slot(cc, *name_idx, *slot) => {}
                // A captured `$` variable read by its name: the value the body
                // ends with, whose container is handed out, or one the body
                // also writes.
                OpCode::GetGlobal(name_idx, _)
                    if op.names_enclosing_lexical()
                        && cc.const_sym(*name_idx).with_str(plain_scalar_name) =>
                {
                    named_captures.push(cc.const_sym(*name_idx));
                }
                // A store to one, which its shared cell takes.
                OpCode::SetGlobal(name_idx, _)
                | OpCode::CheckReadOnlyModify(name_idx)
                | OpCode::AtomicCompoundVar { name_idx, .. }
                | OpCode::PostIncrement(name_idx, None)
                | OpCode::PostDecrement(name_idx, None)
                | OpCode::PreIncrement(name_idx, None)
                | OpCode::PreDecrement(name_idx, None)
                    if (op.names_enclosing_lexical() || !matches!(op, OpCode::SetGlobal(..)))
                        && cc.const_sym(*name_idx).with_str(plain_scalar_name)
                        && !cc.locals_sym.contains(&cc.const_sym(*name_idx)) =>
                {
                    written_captures.push(cc.const_sym(*name_idx));
                }
                OpCode::CheckReadOnly(name_idx)
                    if matches!(cc.ops.get(ip + 1),
                        Some(next @ OpCode::SetGlobal(stored, _))
                            if stored == name_idx && next.names_enclosing_lexical()) => {}
                // The same store to a variable the upvalue array holds. Its
                // by-name half runs for what the cell store declines.
                OpCode::SetUpvalue { index, name_idx }
                    if cc.const_sym(*name_idx).with_str(plain_scalar_name) =>
                {
                    upvalues.push(*index);
                    written_captures.push(cc.const_sym(*name_idx));
                }
                OpCode::CheckReadOnly(name_idx)
                    if matches!(cc.ops.get(ip + 1),
                        Some(OpCode::SetUpvalue { name_idx: stored, .. })
                            if stored == name_idx) => {}
                // Names the source of the store that follows, for an array's
                // sake; the store reads no variable by it.
                OpCode::MarkArrayShareSource(_)
                    if matches!(
                        cc.ops.get(ip + 1),
                        Some(
                            OpCode::SetLocalDecl { .. }
                                | OpCode::SetLocal(_)
                                | OpCode::CheckReadOnly(_)
                        )
                    ) => {}
                // The key of `%h{$k} = $v`, kept for the read after the store.
                OpCode::SetLocal(slot)
                    if cc
                        .locals
                        .get(*slot as usize)
                        .is_some_and(|name| name.starts_with(STASH_KEY_SLOT)) =>
                {
                    declared |= 1u64 << slot;
                }
                // The topic as the body's value (`{ $n++; $_ }`): the
                // argument's own container, which the twin finds as it does for
                // a list it makes of its topic.
                OpCode::WrapVarRef {
                    name_idx,
                    slot: u32::MAX,
                    ..
                } if topic_param
                    && cc.const_sym(*name_idx) == crate::symbol::wk::topic()
                    && crate::light_list_items::ends_body(cc, ip) =>
                {
                    lists_topic = true;
                    answers_topic = true;
                    list_items.push(ip as u32);
                }
                OpCode::WrapVarRef { name_idx, .. }
                    if topic_param
                        && cc.const_sym(*name_idx) == crate::symbol::wk::topic()
                        && matches!(cc.ops.get(ip + 1), Some(OpCode::CaptureVarCell)) =>
                {
                    return None;
                }
                // A declared scalar as the body's value: its container is
                // handed out.
                OpCode::WrapVarRef { name_idx, slot, .. }
                    if slot_in(declared, *slot)
                        && names_slot(cc, *name_idx, *slot)
                        && matches!(cc.ops.get(ip + 1), Some(OpCode::CaptureVarCell)) => {}
                // A captured scalar as the body's value, its container too.
                OpCode::WrapVarRef {
                    name_idx,
                    slot: u32::MAX,
                    upvalue,
                } if *upvalue != u32::MAX
                    && cc.ends_body_at(ip + 2)
                    && matches!(cc.ops.get(ip + 1), Some(OpCode::CaptureVarCell))
                    && cc.const_sym(*name_idx).with_str(plain_scalar_name) =>
                {
                    named_captures.push(cc.const_sym(*name_idx));
                }
                // An element of a list literal: a captured variable, whose
                // cell the call holds, or the topic of a twin.
                OpCode::WrapVarRef {
                    name_idx,
                    slot: u32::MAX,
                    upvalue,
                } if *upvalue != u32::MAX
                    && cc.writable_free_scalars.contains(&cc.const_sym(*name_idx))
                    && crate::light_list_items::feeds_list(cc, ip) =>
                {
                    list_upvalues.push(*upvalue);
                    list_items.push(ip as u32);
                }
                OpCode::WrapVarRef {
                    name_idx,
                    slot: u32::MAX,
                    ..
                } if topic_param
                    && cc.const_sym(*name_idx) == crate::symbol::wk::topic()
                    && crate::light_list_items::feeds_list(cc, ip) =>
                {
                    lists_topic = true;
                    list_items.push(ip as u32);
                }
                // An argument that is a variable, with its container.
                OpCode::WrapVarRef { slot, .. } if (*slot as usize) < cc.locals.len() => {
                    wraps_slot = true;
                }
                // An element that is a variable (`($x, $y)`) is boxed into a
                // cell the frame's env then holds under the variable's name.
                OpCode::MakeArray(_) | OpCode::MakeArrayOfRefs(_) | OpCode::MakePair => {
                    boxes_slots |= wraps_slot
                }
                OpCode::WrapVarRef { name_idx, slot, .. } if *slot == u32::MAX => {
                    sourced_captures.push(cc.const_sym(*name_idx));
                }
                OpCode::Decont => {}
                // The value of a body that ends with a variable is marked for
                // the assignment that may follow the call.
                OpCode::MarkReadonlyRwTail => {}
                OpCode::CaptureVarCell
                    if ip > 0 && matches!(cc.ops[ip - 1], OpCode::WrapVarRef { .. }) =>
                {
                    // Handing out a slot's container puts its cell into the
                    // env under the variable's name.
                    boxes_slots |= matches!(
                        cc.ops[ip - 1],
                        OpCode::WrapVarRef { slot, .. } if slot != u32::MAX
                    );
                }
                OpCode::Jump(target)
                | OpCode::JumpIfFalse(target)
                | OpCode::JumpIfTrue(target)
                | OpCode::JumpIfNotNil(target) => {
                    jump_target = jump_target.max(*target as usize);
                }
                // A call whose callee is resolved without a name (a
                // frame-lexical routine, a code value) and whose arguments
                // carry no variable source: no slot of this frame and no name
                // reaches the callee, so nothing binds `is rw` to this frame
                // and nothing is written back to it by name (ADR-19693 D4).
                // An element argument is passed as its own container
                // (ADR-0067), and a `|slip` is spread into values.
                OpCode::CallFunc {
                    name_idx,
                    arg_sources_idx,
                    ..
                } => {
                    if !(call_args_unsourced(cc, *arg_sources_idx) && lexical_call(*name_idx)) {
                        if !cc.const_sym(*name_idx).with_str(plain_routine_name) {
                            return None;
                        }
                        named_calls = true;
                    }
                }
                OpCode::CallFuncNamed { name_idx, .. }
                    if cc.const_sym(*name_idx).with_str(plain_routine_name) =>
                {
                    named_calls = true;
                }
                // `&name(...)` on the closure's captured binding: the callee is
                // read by upvalue index, as a code value on the stack would be
                // (a private `&!name` reads `self`'s attribute instead).
                OpCode::CallOnCodeVar {
                    name_idx,
                    arg_sources_idx,
                    upvalue: Some(index),
                    local_slot: None,
                    ..
                } if call_args_unsourced(cc, *arg_sources_idx)
                    && !cc.const_sym(*name_idx).with_str(|n| n.starts_with('!')) =>
                {
                    upvalues.push(*index);
                    code_var_upvalues.push((*index, *name_idx));
                }
                // One with a variable among its arguments, which the callee may
                // bind: it finds an enclosing one in the capture the frame's
                // tier is linked to, one of this body's own in the tier.
                OpCode::CallOnCodeVar {
                    name_idx,
                    arg_sources_idx,
                    upvalue,
                    local_slot,
                    ..
                } if !crate::opcode::arg_descriptor::stack_arg_kinds(cc, *arg_sources_idx)
                    .named
                    && crate::opcode::arg_descriptor::arg_sources_name_any(
                        cc,
                        *arg_sources_idx,
                    )
                    && match (upvalue, local_slot) {
                        (Some(_), None) => {
                            !cc.const_sym(*name_idx).with_str(|n| n.starts_with('!'))
                        }
                        (None, Some(slot)) => names_code_slot(cc, *slot),
                        _ => false,
                    } =>
                {
                    if let Some(index) = upvalue {
                        upvalues.push(*index);
                        code_var_upvalues.push((*index, *name_idx));
                    }
                    if let Some(slot) = local_slot {
                        undeclared |= (1u64 << slot) & !declared;
                    }
                    if names_own_argument(cc, ip) {
                        needs_names = true;
                    } else {
                        named_calls = true;
                    }
                    sourced_captures.extend(captured_arg_sources(cc, ip));
                }
                // `&g(...)` on a `my &g` of the body.
                OpCode::CallOnCodeVar {
                    upvalue: None,
                    local_slot: Some(slot),
                    arg_sources_idx,
                    ..
                } if slot_in(declared, *slot) && call_args_unsourced(cc, *arg_sources_idx) => {}
                // `f(...)` on a `&f` parameter, whose argument is a code value.
                OpCode::CallOnCodeVar {
                    upvalue: None,
                    local_slot: Some(slot),
                    arg_sources_idx,
                    ..
                } if names_code_slot(cc, *slot) && call_args_unsourced(cc, *arg_sources_idx) => {
                    undeclared |= 1u64 << slot;
                }
                // `&f` itself.
                OpCode::GetCodeVarLocal { slot, .. } if names_code_slot(cc, *slot) => {
                    undeclared |= (1u64 << slot) & !declared;
                }
                // `&!name(...)` reads the attribute from the captured `self`.
                OpCode::CallOnCodeVar {
                    name_idx,
                    upvalue: None,
                    local_slot: None,
                    ..
                } if cc.const_sym(*name_idx).with_str(private_code_attribute)
                    && !cc.locals_sym.contains(&crate::sym!("self")) =>
                {
                    needs_names = true;
                    reads_self = true;
                    sourced_captures.extend(captured_arg_sources(cc, ip));
                }
                // A callee may bind a variable the arguments name, which it
                // finds in the frame's tier.
                OpCode::CallOnValue {
                    arg_sources_idx, ..
                } => {
                    if !call_args_unsourced(cc, *arg_sources_idx) {
                        needs_names = true;
                        sourced_captures.extend(captured_arg_sources(cc, ip));
                    }
                }
                OpCode::Return if routine => {}
                // The value of a routine that ends with a call.
                OpCode::DerefContainer | OpCode::DerefResult => {}
                // The enclosing method's `self`.
                OpCode::GetBareWordOverScalar(name_idx, _)
                    if cc.const_sym(*name_idx) == crate::sym!("self")
                        && !cc.locals_sym.contains(&crate::sym!("self")) =>
                {
                    reads_self = true;
                }
                // The gates of an element-container argument, of the elements
                // `f(|$a)` slips and of an argument that is a method call ask
                // the callee's signature: of a code value on the stack, or of
                // a frame-lexical routine's definition.
                OpCode::IndexArgRef(_)
                | OpCode::SlipArgCells(_)
                | OpCode::MarkRwArgRefContextCallee(_) => match gated_callee(op)? {
                    RwArgCallee::Code
                    | RwArgCallee::DynamicMethod
                    | RwArgCallee::HyperMethod { .. }
                    | RwArgCallee::HyperDynamicMethod => {}
                    RwArgCallee::Named { name_idx } if lexical_call(*name_idx) => {}
                    // The call that follows resolves the same name.
                    RwArgCallee::Named { name_idx }
                        if cc.const_sym(*name_idx).with_str(plain_routine_name) =>
                    {
                        named_calls = true;
                    }
                    // The invocant is on the stack.
                    RwArgCallee::Method { .. } => {}
                    // The binding of the `CallOnCodeVar` that follows.
                    RwArgCallee::CodeVar {
                        upvalue: Some(index),
                        name_idx,
                        ..
                    } => {
                        upvalues.push(*index);
                        code_var_upvalues.push((*index, *name_idx));
                    }
                    RwArgCallee::CodeVar {
                        upvalue: None,
                        local_slot: Some(slot),
                        ..
                    } if names_code_slot(cc, *slot) => {
                        undeclared |= (1u64 << slot) & !declared;
                    }
                    _ => return None,
                },
                // Asks the method call right after it for a container, which
                // takes the request whatever it answers.
                OpCode::MarkAccessorRefContext
                    if matches!(
                        cc.ops.get(ip + 1),
                        Some(OpCode::CallMethodMut { .. } | OpCode::CallMethod { .. })
                    ) => {}
                // `@a Z @b` and `@a X @b` over values on the stack. A user's
                // `infix:<Z>` runs on its own capture, as one of `+` does.
                OpCode::MetaOp {
                    meta: MetaKind::Zip | MetaKind::Cross,
                    op: joined,
                } if joined.with_str(joins_values) => needs_names = true,
                OpCode::CallMethodMut { .. } | OpCode::CallMethod { .. } => {
                    match light_method_site(cc, ip, topic_param)? {
                        LightMethodSite::Param { slot } if !slot_in(declared, slot) => {
                            param_method_sites.push((slot, ip as u32));
                        }
                        LightMethodSite::Param { .. } => needs_names = true,
                        LightMethodSite::Framed { captured } => {
                            needs_names = true;
                            captured_receivers.extend(captured);
                            sourced_captures.extend(captured_arg_sources(cc, ip));
                        }
                    }
                }
                // The container of an element, or its value, for a subscript
                // the body ends with; as `Index`, it reads the stack alone.
                OpCode::IndexTailElem { .. } => {}
                // A captured `@a` or `%h` read by name, and a store to one of
                // its elements: both find the variable in the frame's tier.
                OpCode::GetArrayVar(name_idx)
                | OpCode::GetHashVar(name_idx)
                | OpCode::IndexAssignExprNamed { name_idx, .. }
                | OpCode::PostIncrementIndex(name_idx, None, _)
                | OpCode::PostDecrementIndex(name_idx, None, _)
                | OpCode::PreIncrementIndex(name_idx, None, _)
                | OpCode::PreDecrementIndex(name_idx, None, _)
                    if captured_aggregate(cc, *name_idx) =>
                {
                    needs_names = true;
                    captured_receivers.push(cc.const_sym(*name_idx));
                }
                // A `for` over a variable of the body's own, or a captured one,
                // names it for the write-back a slot-only loop never makes.
                OpCode::TagContainerRef(name_idx, slot)
                    if matches!(cc.ops.get(ip + 1), Some(OpCode::ForLoop(_)))
                        && match slot {
                            Some(slot) => (*slot as usize) < cc.locals.len(),
                            None => captured_aggregate(cc, *name_idx),
                        } => {}
                OpCode::UptoRange => {}
                // A `for` whose variable lives in its own slot. The loop op
                // still saves and restores names, for which the frame needs
                // its tier.
                OpCode::ForLoop(spec) => {
                    declared |= 1u64 << slot_only_loop_variable(cc, spec)?;
                    needs_names = true;
                    loop_end = loop_end.max(spec.body_end as usize);
                }
                OpCode::RestoreForParam => {}
                OpCode::WhileLoop {
                    body_end,
                    label: None,
                    collect: false,
                    isolate_topic: false,
                    ..
                } => {
                    needs_names = true;
                    loop_end = loop_end.max(*body_end as usize);
                }
                // Left to the loop of this body that handles it.
                OpCode::Next(None) | OpCode::Last(None) if ip < loop_end => {}
                // `[+] @b` of a list on the stack, by the operator `+` itself is.
                OpCode::Reduction(spec) if folds_values(cc.reduction_spec(*spec)) => {
                    needs_names = true;
                }
                // `[$x, 1]` and `{ a => $x }` of values on the stack.
                OpCode::MakeRealArray(_) | OpCode::MakeHash(_) => {}
                // `$x ~~ Int`: a type object's own `ACCEPTS`, which sets no
                // `$/`; a user class's may be a method, which needs a frame.
                // So may the `.Numeric` or `.Str` that `$x ~~ 3` and
                // `$x ~~ 'a'` ask of an object.
                OpCode::SmartMatchExpr {
                    rhs_end,
                    rhs_is_match_regex: false,
                    rhs_pure_regex: false,
                    rhs_is_bare_topic: false,
                    ..
                } if *rhs_end as usize == ip + 2
                    && match cc.ops.get(ip + 1) {
                        Some(OpCode::GetBareWord(idx, _)) => {
                            cc.const_sym(*idx).with_str(plain_bare_word)
                        }
                        Some(OpCode::LoadConst(idx)) => matches!(
                            cc.constants[*idx as usize].view(),
                            ValueView::Int(_) | ValueView::Str(_)
                        ),
                        _ => false,
                    } =>
                {
                    needs_names = true;
                }
                // A named argument. Of a variable (`:$x`) it holds the
                // container, as `CaptureVarCell` hands it out.
                OpCode::MakeNamedArg { lazy: false, .. } => {
                    if let Some(OpCode::WrapVarRef { slot, name_idx, .. }) =
                        ip.checked_sub(1).map(|at| &cc.ops[at])
                    {
                        if cc.const_sym(*name_idx) == crate::symbol::wk::topic() {
                            return None;
                        }
                        boxes_slots |= *slot != u32::MAX;
                        needs_names = true;
                    }
                }
                op if Self::op_is_pure(op) => {}
                _ => return None,
            }
        }
        // Only a call that has the frame's env, and a read by name, look for
        // the container.
        if !(named_calls || needs_names)
            && sourced_captures.iter().any(|s| !named_captures.contains(s))
        {
            return None;
        }
        // Every store to an enclosing variable is one of those above. The
        // compiler counts an element store into a `state` variable as one.
        if cc
            .free_var_container_writes
            .iter()
            .any(|s| !(captured_receivers.contains(s) || names_state(cc, *s)))
            || cc
                .free_var_writes
                .iter()
                .any(|s| !(written_captures.contains(s) || captured_receivers.contains(s)))
        {
            return None;
        }
        named_captures.extend(written_captures.iter().copied());
        for names in [&mut named_captures, &mut written_captures] {
            let mut seen: Vec<Symbol> = Vec::new();
            names.retain(|s| {
                let new = !seen.contains(s);
                if new {
                    seen.push(*s);
                }
                new
            });
        }
        // The parameters are the leading slots, and a declared slot is read
        // only after its declaration.
        let params = if topic_param {
            1
        } else if declared == 0 {
            cc.locals.len() as u32
        } else {
            declared.trailing_zeros()
        };
        if declared.count_ones() + params != cc.locals.len() as u32
            || undeclared & declared != 0
            || (bare && params != 0)
        {
            return None;
        }
        // `return` in a closure the body makes ends the routine it is written
        // in, which the full call identifies.
        if makes_closures && (routine || written_params != 0)
            || named_decls && !(makes_closures || named_calls || needs_names)
        {
            return None;
        }
        // A block the body makes may read this frame's `$_`, which is there by
        // name once the closure's capture is.
        if cc.reads_topic && !topic_is_param && !makes_closures {
            return None;
        }
        upvalues.sort_unstable();
        upvalues.dedup();
        Some(LightClosureShape {
            upvalues: upvalues.into_boxed_slice(),
            lex_import_ops,
            lexical_calls: lexical_calls.into_boxed_slice(),
            deferred_slots,
            bare_words: bare_words.into_boxed_slice(),
            code_var_upvalues: code_var_upvalues.into_boxed_slice(),
            param_method_sites: param_method_sites.into_boxed_slice(),
            needs_names,
            captured_receivers: captured_receivers.into_boxed_slice(),
            topic_read_after_method: topic_param && topic_read_after_method(cc),
            topic_read_after_effect: topic_param && topic_read_after_effect(cc),
            topic_args: if topic_param {
                topic_call_args(cc)?
            } else {
                Box::default()
            },
            params,
            topic_param,
            first_param: if topic_param {
                cc.locals.len() as u32 - 1
            } else {
                0
            },
            named_calls,
            sourced_captures: sourced_captures.into_boxed_slice(),
            named_captures: named_captures.into_boxed_slice(),
            reads_self,
            boxes_slots,
            list_items: list_items.into_boxed_slice(),
            list_upvalues: list_upvalues.into_boxed_slice(),
            lists_topic,
            answers_topic,
            computes_with_capture: !topic_param
                && params.checked_sub(1).is_some_and(|last| {
                    cc.locals[last as usize].starts_with('\\')
                        && crate::param_capture_shape::computes_with_elements(cc, last)
                }),
            value_params: if topic_param {
                Default::default()
            } else {
                crate::param_capture_shape::value_params(cc, params)
            },
            written_params,
            makes_closures,
            written_captures: written_captures.into_boxed_slice(),
            bare,
            routine,
        })
    }

    /// The ops that take their operands from the stack and push a result,
    /// touching no variable, frame or control flow outside the body.
    // Cost: O(1).
    pub(crate) fn op_is_pure(op: &OpCode) -> bool {
        crate::param_capture_shape::is_operator(op)
            || matches!(
                op,
                OpCode::LoadConst(_)
                | OpCode::LoadNil
                | OpCode::LoadTrue
                | OpCode::LoadFalse
                | OpCode::InfixMin { .. }
                | OpCode::InfixMax { .. }
                | OpCode::StrictEq
                | OpCode::StrictNe
                | OpCode::BitAnd
                | OpCode::BitOr
                | OpCode::BitXor
                | OpCode::BitShiftLeft
                | OpCode::BitShiftRight
                | OpCode::IntBitNeg
                | OpCode::Dup
                | OpCode::ReplaceBelow(_)
                | OpCode::ReverseTop(_)
                | OpCode::Pop
                | OpCode::SinkPop(..)
                | OpCode::SinkPopKeepProxy(..)
                | OpCode::SinkPopAssign
                | OpCode::ExistsIndexAdv(_)
                | OpCode::MetaAssignIdentity(_)
                // A plain parameter handed out as the body's value (#17134).
                | OpCode::ReadonlyParamCell
                | OpCode::ReadonlyParamLocal(_)
                // Subscripts of a stack value (`$A[4]`, `@s[$j]` once the
                // upvalue is on the stack).
                | OpCode::Index { .. }
                // The element-cell producer (`|$A[1..3]` before `MakeSlip`,
                // `$A[0].method`) reads only the container and key on the
                // stack. A vivifying one may store into a location, so it
                // stays out.
                | OpCode::IndexInvocantRef { vivify: false, .. }
                | OpCode::IndexAutovivifyLazyTerminal { .. }
                // Value constructors over stack operands.
                | OpCode::MakeRange
                | OpCode::MakeRangeExcl
                | OpCode::MakeRangeExclStart
                | OpCode::MakeRangeExclBoth
                | OpCode::JunctionAny
                | OpCode::JunctionAll
                | OpCode::JunctionOne
                | OpCode::JunctionAnyN(_)
                | OpCode::JunctionAllN(_)
                | OpCode::JunctionOneN(_)
                | OpCode::ListRepeat {
                    fresh: false,
                    thunk: false,
                }
                | OpCode::SetElem
                | OpCode::SetCont
                | OpCode::MakeSlip
                | OpCode::MakeListSlip(0)
                | OpCode::MakeArray(_)
                | OpCode::MakeArrayOfRefs(_)
                | OpCode::MakePair
                | OpCode::ContainerizePair
                | OpCode::DeitemizeZen
            )
    }
}

/// The callee whose signature the argument gate `op` asks.
// Cost: O(1).
fn gated_callee(op: &OpCode) -> Option<&RwArgCallee> {
    match op {
        OpCode::IndexArgRef(index) => Some(&index.mark.callee),
        OpCode::SlipArgCells(slip) => Some(&slip.mark.callee),
        OpCode::MarkRwArgRefContextCallee(mark) => Some(&mark.callee),
        _ => None,
    }
}

/// Whether `Z` or `X` with the operator `op` joins the elements it pairs
/// without a name lookup: the bare `Z`, and the operators
/// [`LightClosureShape::op_is_pure`] admits as ops of their own.
// Cost: O(1), a short name compare.
fn joins_values(op: &str) -> bool {
    matches!(op, "" | "," | "=>" | "~" | "+" | "-" | "*" | "/")
}

/// The storage name of an ordinary `$` variable: no sigil, twigil, package or
/// internal mark, and not the topic.
// Cost: O(|name|).
pub(crate) fn plain_scalar_name(name: &str) -> bool {
    name.starts_with(|c: char| c.is_alphabetic())
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || matches!(c, '_' | '-' | '\''))
        && name != "self"
}

/// Whether `name` is the storage name of a private `&!name` attribute.
// Cost: O(|name|).
fn private_code_attribute(name: &str) -> bool {
    name.strip_prefix('!').is_some_and(plain_scalar_name)
}

/// Whether `slots` holds `slot`.
// Cost: O(1).
fn slot_in(slots: u64, slot: u32) -> bool {
    slot < 64 && slots & (1u64 << slot) != 0
}

/// Whether local `slot` is a plain `&f`.
// Cost: O(n), n = the name's length.
fn names_code_slot(cc: &CompiledCode, slot: u32) -> bool {
    slot < 64
        && cc.local_sym(slot as usize).is_some_and(|name| {
            name.with_str(|n| n.strip_prefix('&').is_some_and(plain_scalar_name))
        })
}

/// Whether the name constant `name_idx` is local `slot`'s own name.
// Cost: O(1) (interned symbols).
fn names_slot(cc: &CompiledCode, name_idx: u32, slot: u32) -> bool {
    cc.local_sym(slot as usize) == Some(cc.const_sym(name_idx))
}

/// Whether a call site's argument descriptor names no variable source and no
/// named argument: every position is `NIL` (a value or an element container)
/// or a `|slip`.
// Cost: O(a), a = the call site's arguments.
fn call_args_unsourced(cc: &CompiledCode, arg_sources_idx: Option<u32>) -> bool {
    !crate::opcode::arg_descriptor::arg_sources_name_any(cc, arg_sources_idx)
        && !crate::opcode::arg_descriptor::stack_arg_kinds(cc, arg_sources_idx).named
}

/// Whether a reduction folds a list with a built-in operator on values.
// Cost: O(1).
fn folds_values(spec: crate::compiled_operator::ReductionSpec) -> bool {
    !(spec.shortcircuit || spec.negate)
        && matches!(spec.base_str(), "+" | "*" | "~" | "min" | "max")
}

/// A bare word the light call may read through its site memo: letters,
/// digits, `_`, `-` and `::` separators, no `CORE::` prefix (the setting's
/// own lookup), no smiley, subscript or sigil.
// Cost: O(|name|).
fn plain_bare_word(name: &str) -> bool {
    name.starts_with(|c: char| c.is_alphabetic() || c == '_')
        && !name.starts_with("CORE::")
        && name
            .chars()
            .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == ':')
        && !name
            .split("::")
            .any(|part| part.is_empty() || part.contains(':'))
}

/// Whether `cc`'s own ops name `$_`, rather than those of a block nested in it
/// ([`CompiledCode::reads_topic`] is set by either).
// Cost: O(c), c = constants.
fn names_own_topic(cc: &CompiledCode) -> bool {
    cc.constants
        .iter()
        .any(|c| c.as_str().is_some_and(|s| s == "_"))
}
