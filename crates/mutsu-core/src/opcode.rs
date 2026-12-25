pub mod arg_descriptor;
mod attribute_decl;
mod borrow_call_sites;
mod by_name_reason;
mod capture_free_closure;
pub mod compound_store_sites;
mod container_use;
pub mod default_prologue_scan;
pub mod fast_param_check;
pub mod frame_needs;
pub mod inline_param_admission;
pub mod named_fast;
mod owed_arg_sites;
mod param_type_cache;
pub mod positional_prologue;
pub mod subscript_target_sites;
mod topic_param_code;
pub use borrow_call_sites::{BorrowCallShape, MAX_BORROWED_OPERANDS};
pub use by_name_reason::ByNameReason;
pub use compile_latches::{CompileLatchSet, record_compile_latches, replay_compile_latches};
pub use param_type_cache::{ParamTypeCache, ParamTypeKey, ParamTypeKeys};
mod class_body_free_vars;
mod compile_latches;
mod control_reflection;
mod env_free_decl_slots;
pub use env_free_decl_slots::{
    ENV_FREE_DECL_ARRAY, ENV_FREE_DECL_ARRAY_SYNCED, ENV_FREE_DECL_CELLED, ENV_FREE_DECL_HASH,
    ENV_FREE_DECL_HASH_SYNCED, ENV_FREE_DECL_LEAN_BOUND, ENV_FREE_DECL_LEAN_TERM, ENV_FREE_DECL_OK,
};
mod fixed_container_locals;
#[cfg(feature = "jit")]
pub mod kernel_slot;
pub mod leaf_closure;
mod lexsub_free_slots;
#[cfg(test)]
#[path = "opcode/nested_decl_names_tests.rs"]
mod nested_decl_names_tests;
mod proto_decl;
mod readonly_loop_params;
mod reflective_names;
mod regex_code_writes;
pub mod spec_profile;
mod state_slot_flags;
use crate::value::HostValueExt;
use crate::value::LiteralValueExt;
use compile_latches::CompileLatch;
use reflective_names::{names_package_member_prefix, pseudo_stash_names_enclosing_scope};
mod role_body_outer_refs;
mod sigilless_given_tag;
mod stmt_pool_closures;
mod upvalue_index_fuse;
pub use upvalue_index_fuse::UpvalueKey;

pub use attribute_decl::{AttrDeclChunks, CompiledAttrDecl};

use std::sync::Arc;
use std::sync::atomic::{AtomicBool, Ordering};

use crate::ast::{Expr, ParamDef, ReadonlyKind, Stmt};
use crate::symbol::Symbol;
use crate::value::{Value, ValueView};

/// Monotonic, process-global flag: set at compile time when any compiled code
/// contains an op that can read a *caller frame's* lexical by dynamic name --
/// `CALLER::`/`OUTER::` access, symbolic dereference `::($name)`, pseudo-stash
/// access, indirect code lookup, or an `EVAL`/`EVALFILE` call (which compiles
/// and runs a string in the caller's lexical scope).
///
/// The compiled-function light call path uses this to decide whether it may
/// skip writing a *slot-only* parameter (one not in `needs_env_sync`, read only
/// via `GetLocal`) into the interpreter's shared `env`: if no such reflective
/// reader exists anywhere in the program, the param can stay purely in the VM's
/// `locals` (dual-store decoupling, docs/vm-dual-store.md). The flag is
/// monotonic and global, so `true` only ever forces the (correct) full param
/// write -- an over-set is conservative, never wrong.
static REFLECTIVE_NAME_ACCESS_SEEN: AtomicBool = AtomicBool::new(false);

/// The part of [`REFLECTIVE_NAME_ACCESS_SEEN`] that is not an `EVAL`: set by
/// the ops that can read *another* frame's lexical (`CALLER::`, symbolic
/// dereference, pseudo-stashes, ...). An `EVAL` resolves names in the scope it
/// is written in (and its enclosing scopes), so a routine's parameters and
/// local stores need the env write only when this latch is set or the chunk's
/// own flag says it (or a closure/routine nested in it) holds the `EVAL`
/// ([`CompiledCode::mirrors_all_params`], #14337, #15048).
// Process flag: the reader names a variable of a caller at run time, so any frame that
// calls anything may be the one it reads; the frame cannot tell beforehand.
static NON_EVAL_REFLECTIVE_SEEN: AtomicBool = AtomicBool::new(false);

/// Process-global latch: some compiled code reads the *immediate* caller's frame
/// by name (`CALLER::<$x>`, a bare `CALLER::` stash, `&CALLER::LEXICAL::(..)`).
/// Such a reader is never a light call (`uses_callframe`), so it is reached
/// through `push_caller_env`, which then copies the slot-only locals of the
/// calling frame into the entry it pushes (`flush_calling_frame_slots`) -- the
/// reader no longer forces every routine to mirror its parameters and every
/// local store to write `env` (#14337, #15048).
/// Deeper (`CALLER::CALLER::`) and cascading (`CALLERS::`) readers keep
/// [`NON_EVAL_REFLECTIVE_SEEN`].
// Process flag: as `NON_EVAL_REFLECTIVE_SEEN`: whoever this body calls, at any later
// time, may be the reader.
static CALLER_FRAME_READ_SEEN: AtomicBool = AtomicBool::new(false);

/// Process-global latch: some compiled code calls `callframe` and names a
/// `my` method (#21699). A TRIR frame keeps its lexicals in registers, so
/// `callframe(N).my` cannot read them. While this is set every TRIR door
/// declines and routines run as bytecode.
// Process flag: `callframe(N)` counts frames at run time, so any live frame may be the
// one whose lexicals it lists.
static CALLFRAME_SEEN: AtomicBool = AtomicBool::new(false);

/// See [`CALLFRAME_SEEN`].
#[inline]
pub fn callframe_possible() -> bool {
    CALLFRAME_SEEN.load(Ordering::Relaxed)
}

/// See [`CALLER_FRAME_READ_SEEN`].
#[inline]
pub fn caller_frame_read_possible() -> bool {
    CALLER_FRAME_READ_SEEN.load(Ordering::Relaxed)
}

/// Process-global latch: some compiled code reads a lexical of a caller frame
/// that need not be its immediate caller, by a spelling that only latches
/// [`CALLER_FRAME_READ_SEEN`]: `nqp::getlexcaller` / `nqp::bindlexdyn` walk
/// every caller frame, and a 6.e `CALLERS::<$x>` searches outward from the
/// immediate caller (#18836). Every other deeper reader (`CALLER::CALLER::`,
/// a cascading `CALLERS::`) latches [`NON_EVAL_REFLECTIVE_SEEN`].
///
/// A light call's caller-frame entry is only ever a deeper frame to such a
/// reader, because a reader of the immediate caller is never a light call
/// (`uses_callframe`). So while neither latch is set, the light call defers
/// copying its caller's slot-only locals (`push_light_call_caller_frame`), and
/// `callframe(N)` copies them when it builds that frame's `.my` (#7565).
static DEEP_CALLER_READ_SEEN: AtomicBool = AtomicBool::new(false);

/// See [`DEEP_CALLER_READ_SEEN`].
#[inline]
pub fn deep_caller_read_possible() -> bool {
    DEEP_CALLER_READ_SEEN.load(Ordering::Relaxed)
}

/// True if any compiled code may read a caller frame's lexical by dynamic name.
/// See [`REFLECTIVE_NAME_ACCESS_SEEN`].
#[inline]
pub fn reflective_name_access_possible() -> bool {
    REFLECTIVE_NAME_ACCESS_SEEN.load(Ordering::Relaxed)
}

/// True if any compiled code may read another frame's lexical by name (the
/// non-`EVAL` part of [`reflective_name_access_possible`]).
#[inline]
pub fn non_eval_reflective_possible() -> bool {
    NON_EVAL_REFLECTIVE_SEEN.load(Ordering::Relaxed)
}

/// Process-global latch: set once any compiled chunk anywhere in the program
/// calls `callsame`/`nextsame`/`callwith`/`nextwith` (see
/// [`CompiledCode::uses_dispatcher`], which answers the same question for one
/// chunk), or merely names one of those or `nextcallee`/`lastcall` in its
/// constant pool (see [`note_dispatcher_mention`]).
///
/// Only those six builtins ever read a method dispatch frame, so method
/// dispatch uses the latch to decide whether to build one at all: a program
/// that never defers skips the per-call candidate expansion, argument
/// matching and frame push entirely (#9494 — a multi-method call on a class
/// with three `push` candidates spent half its time building a frame nothing
/// would read). The flag is monotonic and global, so an over-set only ever
/// forces the (correct) frame.
static DISPATCHER_SEEN: AtomicBool = AtomicBool::new(false);

/// True if any compiled code in this program may defer to the next dispatch
/// candidate. See [`DISPATCHER_SEEN`].
#[inline]
pub fn dispatcher_possible() -> bool {
    DISPATCHER_SEEN.load(Ordering::Relaxed)
}

/// A symbol set as a `Vec` in name order. The compiler's analyses collect into
/// `HashSet`s whose iteration order depends on each process's hash seed, and
/// the resulting lists are stored in compiled code: sorting them makes a
/// compile reproducible, which the compiled-bytecode cache's verify mode
/// relies on (ADR-11756 §2.5).
// Cost: O(k log k), k = symbols in the set.
pub fn sorted_by_name(set: impl IntoIterator<Item = Symbol>) -> Vec<Symbol> {
    let mut out: Vec<Symbol> = set.into_iter().collect();
    out.sort_by(|a, b| a.as_str().cmp(b.as_str()));
    out
}

/// Process-global latch: set once any compilation unit anywhere in the program
/// mentions `samewith` (see [`note_dispatcher_mention`]).
///
/// The samewith context a method call pushes carries the routine's name, the
/// invocant and a copy of the call's arguments. Only `samewith`, the deferral
/// builtins ([`DISPATCHER_SEEN`]) and the gather-body capture of them read
/// the invocant and arguments; every other reader (a parameter-binding error
/// message) wants the name alone. So a program that names none of those never
/// needs the copies, and `Interpreter::push_method_samewith_context` pushes
/// the name only. Monotonic and global, so an over-set only forces the full
/// context.
static SAMEWITH_SEEN: AtomicBool = AtomicBool::new(false);

/// True if any compiled code in this program may read a samewith context's
/// invocant or arguments. See [`SAMEWITH_SEEN`].
#[inline]
pub fn samewith_context_possible() -> bool {
    SAMEWITH_SEEN.load(Ordering::Relaxed) || DISPATCHER_SEEN.load(Ordering::Relaxed)
}

/// Set [`DISPATCHER_SEEN`] when `s` mentions a dispatch-frame builtin, and
/// [`SAMEWITH_SEEN`] when it mentions `samewith`. Called
/// on every compilation unit's source text before it is parsed (or served from
/// the precompilation cache), and on every string entering a constant pool —
/// every call of one reaches the pool as its name (a call, a bare word, an
/// `&callsame` reference). Text that merely contains one of the names (a
/// comment, a string) trips it too; that is a harmless over-set.
// Cost: O(n), n = bytes of `s` (only while the latch is still unset).
#[inline]
pub fn note_dispatcher_mention(s: &str) {
    if !SAMEWITH_SEEN.load(Ordering::Relaxed) && crate::ascii_scan::has_ascii(s, "samewith") {
        SAMEWITH_SEEN.store(true, Ordering::Relaxed);
    }
    if !compile_latches::dispatcher_settled()
        && (crate::ascii_scan::has_ascii(s, "call") || crate::ascii_scan::has_ascii(s, "next"))
        && [
            "callsame",
            "callwith",
            "nextsame",
            "nextwith",
            "nextcallee",
            "lastcall",
        ]
        .iter()
        .any(|name| crate::ascii_scan::has_ascii(s, name))
    {
        CompileLatch::Dispatcher.set();
    }
}

/// The MOP macro a `MopMacro` op answers (ADR-22082 D1). Rakudo compiles a
/// plain identifier call of each to a primitive op on the value, never a
/// method dispatch, so the op names it by kind and its handler tests no name.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum MopMacroKind {
    /// `.WHAT`: the value's type object.
    What,
    /// `.HOW`: the value's meta-object.
    How,
    /// `.WHO`: the package's stash.
    Who,
    /// `.WHERE`: the value's identity address.
    Where,
    /// `.REPR`: the value's representation name.
    Repr,
    /// `.DEFINITE`: whether the value is a concrete instance.
    Definite,
    /// `.VAR`: the operand's container, or the value when it is none. Its
    /// operand keeps its container (ADR-22082 D2); a variable operand is the
    /// variable's container load and does not reach the op.
    Var,
}

impl MopMacroKind {
    /// The macro a plain identifier method name is, if it is one whose operand
    /// is read as a value. `.VAR` is compiled by its own arms (D2).
    // Cost: O(1).
    pub fn of_method(name: &str) -> Option<Self> {
        Some(match name {
            "WHAT" => Self::What,
            "HOW" => Self::How,
            "WHO" => Self::Who,
            "WHERE" => Self::Where,
            "REPR" => Self::Repr,
            "DEFINITE" => Self::Definite,
            _ => return None,
        })
    }

    /// The macro's name, as written.
    // Cost: O(1).
    pub fn name(self) -> &'static str {
        match self {
            Self::What => "WHAT",
            Self::How => "HOW",
            Self::Who => "WHO",
            Self::Where => "WHERE",
            Self::Repr => "REPR",
            Self::Definite => "DEFINITE",
            Self::Var => "VAR",
        }
    }
}

/// Which bracket a subscript was written with. Carried in bits 8-9 of the
/// `ExistsIndexAdv` / `ExistsIndexNamedAdv` flag word so the VM can pick the
/// subscript protocol from the *syntax* rather than guessing from the index's
/// runtime type: `$c[0]` is `EXISTS-POS`/`AT-POS` and `$c{0}` is
/// `EXISTS-KEY`/`AT-KEY`, however the index happens to be typed.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum SubscriptKind {
    /// The subscript's bracket is not recorded (a zen slice, or a target the
    /// compiler did not recognise as an `Index`). The VM falls back to the
    /// index-type heuristic.
    Unknown = 0,
    /// Written with `[...]`.
    Positional = 1,
    /// Written with `{...}` or `<...>`.
    Associative = 2,
}

impl SubscriptKind {
    const SHIFT: u32 = 8;
    const MASK: u32 = 0b11;

    /// The kind of a subscript written with `[...]` when `is_positional`.
    #[inline]
    pub fn from_is_positional(is_positional: bool) -> Self {
        if is_positional {
            SubscriptKind::Positional
        } else {
            SubscriptKind::Associative
        }
    }

    /// This kind's contribution to an `ExistsIndexAdv` flag word.
    #[inline]
    pub fn to_flag_bits(self) -> u32 {
        (self as u32) << Self::SHIFT
    }

    /// The kind recorded in an `ExistsIndexAdv` flag word.
    #[inline]
    pub fn from_flags(flags: u32) -> Self {
        match (flags >> Self::SHIFT) & Self::MASK {
            1 => SubscriptKind::Positional,
            2 => SubscriptKind::Associative,
            _ => SubscriptKind::Unknown,
        }
    }
}

/// Base binary operation for a fused compound-assignment opcode
/// (`$x OP= rhs`). Each variant maps to the same `exec_*_op` the plain
/// `Binary` path uses, so the fused op shares exact operator semantics.
/// See `OpCode::AtomicCompoundVar`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum CompoundBaseOp {
    Add,
    Sub,
    Mul,
    Div,
    Mod,
    Pow,
    Concat,
    BitAnd,
    BitOr,
    BitXor,
    BitShiftLeft,
    BitShiftRight,
    IntDiv,
    IntMod,
    Gcd,
    Lcm,
    InfixMin,
    InfixMax,
    StringRepeat,
}

impl CompoundBaseOp {
    /// Map a base binary `OpCode` to its fusable `CompoundBaseOp`, or `None`
    /// if compound-assignment fusion is not supported for that operator.
    pub fn from_opcode(op: &OpCode) -> Option<CompoundBaseOp> {
        Some(match op {
            OpCode::Add => CompoundBaseOp::Add,
            OpCode::Sub => CompoundBaseOp::Sub,
            OpCode::Mul => CompoundBaseOp::Mul,
            OpCode::Div => CompoundBaseOp::Div,
            OpCode::Mod => CompoundBaseOp::Mod,
            OpCode::Pow => CompoundBaseOp::Pow,
            OpCode::Concat => CompoundBaseOp::Concat,
            OpCode::BitAnd => CompoundBaseOp::BitAnd,
            OpCode::BitOr => CompoundBaseOp::BitOr,
            OpCode::BitXor => CompoundBaseOp::BitXor,
            OpCode::BitShiftLeft => CompoundBaseOp::BitShiftLeft,
            OpCode::BitShiftRight => CompoundBaseOp::BitShiftRight,
            OpCode::IntDiv => CompoundBaseOp::IntDiv,
            OpCode::IntMod => CompoundBaseOp::IntMod,
            OpCode::Gcd => CompoundBaseOp::Gcd,
            OpCode::Lcm => CompoundBaseOp::Lcm,
            OpCode::InfixMin => CompoundBaseOp::InfixMin,
            OpCode::InfixMax => CompoundBaseOp::InfixMax,
            OpCode::StringRepeat => CompoundBaseOp::StringRepeat,
            _ => return None,
        })
    }

    /// The `infix:<OP=>` sub name a user can declare to override this
    /// compound-assignment operator directly (distinct from overriding the
    /// base `infix:<OP>`, e.g. `multi sub infix:<+=> ($a is rw, $b) { ... }`
    /// — roast S06-operator-overloading/infix.t).
    pub fn user_infix_name(self) -> &'static str {
        use CompoundBaseOp::*;
        match self {
            Add => "infix:<+=>",
            Sub => "infix:<-=>",
            Mul => "infix:<*=>",
            Div => "infix:</=>",
            Mod => "infix:<%=>",
            Pow => "infix:<**=>",
            Concat => "infix:<~=>",
            BitAnd => "infix:<+&=>",
            BitOr => "infix:<+|=>",
            BitXor => "infix:<+^=>",
            BitShiftLeft => "infix:<+<=>",
            BitShiftRight => "infix:<+>=>",
            IntDiv => "infix:<div=>",
            IntMod => "infix:<mod=>",
            Gcd => "infix:<gcd=>",
            Lcm => "infix:<lcm=>",
            InfixMin => "infix:<min=>",
            InfixMax => "infix:<max=>",
            StringRepeat => "infix:<x=>",
        }
    }
}

/// LHS writeback target of `OpCode::SmartMatchExpr`, boxed to keep the opcode
/// at 48 bytes. A destructive RHS (`s///` / `tr///`) mutates the topic alias,
/// and the modified topic must flow back into the LHS lvalue.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum SmartMatchLhs {
    /// `$x ~~ s///` — write the modified topic back into the named variable.
    /// `slot` is the compile-time-resolved local slot when the name is a
    /// current-scope local (§1.5: bakes the scope-correct slot so the
    /// writeback does not re-resolve the name at run time — see
    /// docs/archive/lexical-scope-slot-campaign.md); `None` keeps the env-by-name path.
    /// `implicit_topic` marks the LHS the compiler SYNTHESIZED for a bare
    /// regex (`/a/`, `if /a/`, `so /a/`) rather than one the source wrote.
    /// Rakudo coerces that subject quietly, while an explicit `$_ ~~ /a/`
    /// warns -- see `Interpreter::quiet_topic_for_regex_match`.
    Var {
        name: String,
        slot: Option<u32>,
        implicit_topic: bool,
        /// The variable is a plain `my int $x` / `my num $n` / `my str $s`
        /// declaration. RakuAST reads such a variable boxed, so `$x ~~ int`
        /// is `False`; a native parameter, a loop parameter and a
        /// destructured `my int ($p, $q)` keep matching the native type.
        boxed_native: bool,
        /// The native type (`int`, `num64`, ...) the compiler knows the variable
        /// was declared with by a parameter or a destructured declaration, whose
        /// value is read as that native type. `None` for everything else.
        native_declared: Option<String>,
    },
    /// `$obj.meth ~~ s///` — the LHS is a zero-arg method call on a variable
    /// (an `is rw` accessor in Raku, whose returned container the substitution
    /// writes through). mutsu's method calls return plain values, so the VM
    /// re-invokes the accessor as an lvalue (`$obj.meth = <modified topic>`)
    /// after a destructive RHS actually modified the topic (Text::CSV's
    /// `$f.text ~~ s{ <[\ \t]>+ $ } = ""` allow_whitespace trimming).
    Method {
        obj: String,
        obj_slot: Option<u32>,
        method: String,
    },
}

/// What a `for` loop does when its source evaluates to a `Failure`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum FailedSource {
    /// The source is a container or an itemized value (`for $x`,
    /// `for $(f())`): the Failure is its one item.
    IsItem,
    /// The source is an element or a symbolic name (`for @a[$i]`): one that
    /// holds a Failure is its item, one that is missing throws.
    ThrowsIfMissing,
    /// The source is a plain value (`for f()`): iterating the Failure throws.
    Throws,
}

/// Payload of `OpCode::ForLoop`, boxed to keep `size_of::<OpCode>()` small.
/// This is by far the widest instruction (it used to carry three `Vec<String>`s
/// plus two `Option<String>`s inline, padding EVERY opcode in every
/// `Vec<OpCode>` to 192 bytes — see docs/opcode-design-review.md). The VM
/// borrows the boxed spec directly, so executing a `for` loop no longer clones
/// any of these fields.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct ForLoopSpec {
    /// Entering the loop enters a new clone of its block, so the body's `state`
    /// variables and `once`s start afresh. Not for a statement modifier over a
    /// statement that is no block (`(state $x = 0)++ for ^3`): they belong to
    /// the block around the loop.
    pub fresh_state: bool,
    pub param_idx: Option<u32>,
    pub param_local: Option<u32>,
    /// Local slot the frame holds for the TOPIC (`_`), when it has one — a
    /// `sub f ($_) { … }` parameter or a `my $_`. Distinct from `param_local`,
    /// which is the *named* loop parameter's slot.
    ///
    /// A `for` block binds `$_` as its own implicit parameter, but mutsu keeps
    /// the loop topic in `env`. When the enclosing frame also has a `_` slot the
    /// body reads that slot (`GetLocal`), so the loop's topic went unseen and
    /// `sub f($_) { for 1,2,3 { say $_ } }` printed the argument three times.
    /// The loop mirrors each item into this slot and restores the entry value on
    /// exit, exactly as `exec_given_op` does for `given`/`with`. Only set for an
    /// implicit-topic loop (a named parameter does not rebind `$_`).
    pub topic_local: Option<u32>,
    /// `topic_local` is the loop's OWN topic slot (a fresh hidden local the
    /// compiler gave a body that cannot observe its topic's container,
    /// `for_topic_alias::topic_alias_unobservable`), and the body reads `$_`
    /// only through it. The VM may then skip binding the env's `_` per item:
    /// nothing in the body reads the topic by name, and the env keeps the
    /// enclosing topic, which is what a `$_` after the loop reads anyway.
    pub topic_slot_only: bool,
    /// `topic_local` is the loop's own topic slot (`__mutsu_for_topic`) for a
    /// body the `given` slice's allow-list proves reads `$_` only through
    /// the compiler (ADR-19613 D1, `given_topic_slot::topic_slot_closed`).
    /// Unlike [`Self::topic_slot_only`] the body may hand `$_` to a callee
    /// that writes through it, so the slot holds the element's own cell when
    /// the loop has one. The VM binds the item in the slot alone, and also in
    /// the env's `_` only while the program may read lexicals by a run-time
    /// name (`reflective_name_access_possible` / `caller_frame_read_possible`).
    pub topic_slot_alias: bool,
    /// The single named parameter (`-> $w`) is read only through its fresh
    /// slot `param_local`: the body cannot observe how it is bound
    /// (`for_topic_alias::param_alias_unobservable`), so the VM may skip its
    /// per-item env binding and readonly mark. The loop still saves and
    /// restores the name's prior binding (`RestoreForParam`).
    pub param_slot_only: bool,
    /// Local slot of the hidden per-iteration batch (`__mutsu_for_chunk`) a
    /// multi-parameter loop (`-> $k, $v`) hands to its parameter binds. The
    /// binds are compiled into the body prefix and read the slot; without it
    /// the batch went through `env` by name, a hash insert per iteration and a
    /// chain walk per read (#17530: ~35k instructions per iteration of a
    /// `for %h.kv -> $k, $v { }` body). `None` keeps the by-name env key.
    pub chunk_local: Option<u32>,
    /// The first of a multi-parameter loop's consecutive parameter slots, one
    /// per `multi_param_names` entry under a hidden name, when the VM binds
    /// each batch straight into them (`for_multi_slot`): every parameter is a
    /// plain required `$name` the body reaches only through its slot. There
    /// is no bind prefix and no `chunk_local` then.
    pub multi_param_slot_base: Option<u32>,
    /// Local slot that owns the iterable container (`$b` in `for $b.pairs`,
    /// `%h` in `for %h.values`). Pair/value alias writeback reaches this source
    /// through env today, so ADR-0018 keeps exactly this slot synchronized.
    pub source_container_local: Option<u32>,
    pub body_end: u32,
    /// Local slot holding the materialized callable for an inline `for` block
    /// that references `&?BLOCK`.
    pub block_callable_local: Option<u32>,
    pub label: Option<String>,
    pub arity: u32,
    pub collect: bool,
    /// When true, run the loop body in a spawned thread (race for / hyper for).
    pub threaded: bool,
    /// When true, the named param is writable (via `<->`, `is rw`, or `is copy`).
    pub is_rw: bool,
    /// When true, write back modifications to the source container.
    pub do_writeback: bool,
    /// Param names for multi-param rw for loops (used for writeback).
    pub rw_param_names: Vec<String>,
    /// When true, the iterable is from .kv (key-value pairs).
    /// Writeback only applies to value params (odd-indexed in the chunk).
    pub kv_mode: bool,
    /// Variable names for per-element writeback when the iterable is a list
    /// of scalar variables (e.g. `for ($a, $b, $c) { $_++ }`).
    pub source_var_names: Vec<String>,
    /// Compiler-baked local slot for each `source_var_names` entry (§1.5): the
    /// per-element writeback (`write_back_to_source_var`) writes the mutated
    /// loop value straight into `locals[slot]` instead of re-resolving the
    /// target name via `update_local_if_exists`. `None` for a target with no
    /// local slot (`our`/global/undeclared), which keeps the by-name path.
    /// Parallel to `source_var_names`.
    pub source_var_locals: Vec<Option<u32>>,
    /// When true, Junction items are expanded into their eigenstates
    /// (parameter type is Any or more specific, not Mu or Junction).
    pub autothread_junctions: bool,
    /// When true, the loop block's explicit signature declares zero *positional*
    /// parameters -- rakudo's `.count` is 0. Both `-> { ... }` and a signature
    /// whose only parameters are named slurpies (`-> *%h { ... }`) qualify.
    /// The loop still hands the block one element per iteration, so the first
    /// invocation dies with "Too many positionals passed" as soon as the source
    /// has any element at all (an empty source runs the block zero times and is
    /// fine). Computed by `Compiler::for_zero_positional_params`.
    pub zero_positional_params: bool,
    /// The loop is compiled in a fatal scope (a `try` block, `use fatal`),
    /// binds one element per iteration and collects nothing: an element that
    /// is a Failure is thrown when the loop reaches it, before the body runs
    /// (#23331).
    pub fatal_items: bool,
    /// Names of multi-param bindings (for `-> $a, \b, $c` loops).
    /// Used to temporarily clear sigilless readonly flags before binding.
    pub multi_param_names: Vec<String>,
    /// The parameters the body prefix marks read-only by name
    /// (`Stmt::MarkReadonly`). The loop puts back what the names were before
    /// it, however it is left.
    pub readonly_marked_names: Vec<String>,
    /// Whether each multi-param binding carries `is copy`, parallel to
    /// `multi_param_names`. This lets the VM reify a copied `@` parameter's
    /// List value into a mutable Array before the bind-prefix assignments run.
    pub multi_param_is_copy: Vec<bool>,
    /// Whether each multi-param binding DECLARES a writable container
    /// (`is rw`, or any non-sigilless parameter of a `<->` block), parallel to
    /// `multi_param_names`. Such a parameter cannot bind an item that has no
    /// container behind it, and raku fails the bind with `X::Parameter::RW`
    /// whether or not the body assigns. A sigilless `\v` is excluded (it binds
    /// the bare item and only dies on assignment), and so is a slurpy.
    ///
    /// Distinct from [`Self::rw_param_names`], which also names the `.kv` key
    /// and every sigilless slot because it drives the writeback, not the bind.
    pub multi_param_declared_rw: Vec<bool>,
    /// Compiler-baked local slot for each `multi_param_names` entry, when the
    /// name already has one in the enclosing scope. A multi-param loop
    /// declares its parameters (`build_for_bind_stmts`), so a name an enclosing
    /// scope declared gets a fresh shadow slot and this one is left alone; a
    /// name whose slot has no enclosing declaration (a free variable's slot)
    /// is reused by the declaration and overwritten for the loop's duration.
    /// `None` when `name` has no local slot before the loop.
    /// Parallel to `multi_param_names`. Lets the VM restore the pre-loop value
    /// straight into that slot after the loop, mirroring `param_local` for the
    /// single-param form — see `todo/tickets/for-multi-param-shadow-clobbers-outer-lexical.md`.
    pub multi_param_locals: Vec<Option<u32>>,
    /// Declared type constraint of the single named loop parameter
    /// (`for @a -> Int $x { ... }`), if any. `None` for an untyped param, a
    /// multi-param loop, or no named param at all. Checked once per
    /// iteration against the bound item, raising `X::TypeCheck::Binding::Parameter`
    /// on mismatch (`todo/tickets/for-loop-multi-param-types-unenforced.md`).
    pub param_type_constraint: Option<String>,
    /// Declared type constraints for a multi-param loop (`-> Str $k, Int $v`),
    /// parallel to `multi_param_names`. `None` per-entry for an untyped param.
    pub multi_param_type_constraints: Vec<Option<String>>,
    /// When true, the iterable is a `.pairs`/`.antipairs` transform: the
    /// loop variable is a `Pair` that *wraps* the source element, not the
    /// element itself. The plain (topic/named) per-element source writeback
    /// is suppressed (it would overwrite the element with the Pair); the
    /// source tag is still kept so the Pair's rw `.value` alias can detect
    /// immutability and propagate.
    pub loop_var_wraps_element: bool,
    /// When true, the iterable is `%h.values` / `$b.values` on a variable:
    /// the loop variable (`$_` / a plain named param) aliases the container's
    /// *value*, so a `$_ = ...` topic assignment writes back to the source by
    /// key order (`$_ = X for %h.values` mutates `%h`; `for $b.values` mutates
    /// a mutable MixHash/BagHash). The VM branches on the runtime container
    /// type. Distinguished from bare `for %h` (Pairs, no value writeback) and
    /// `.keys` (read-only).
    pub values_mode: bool,
    /// When true, the iterable is an explicit `.list` call on a scalar
    /// variable (`for $x.list`). Unlike the `@$x` spelling, a scalar `.list`
    /// call preserves the scalar's own container when it produces one item,
    /// so an aliasing loop parameter must be allowed to bind that container
    /// even when the scalar holds a plain value rather than an Array.
    pub scalar_list_source: bool,
    /// The bare source array variable name for `for @a` (without sigil), when
    /// the iterable is a single plain array variable. Enables live-array
    /// iteration: if the loop body pushes onto `@a`, the loop keeps yielding
    /// the newly-appended tail (raku semantics). `None` for any non-trivial
    /// iterable. Separate from `source_var_names` (a per-index scalar-list
    /// writeback mechanism that must NOT be populated for a `@`-source).
    pub single_array_source: Option<String>,
    /// Compiler-baked local slot for `single_array_source` (§1.5): the
    /// live-array re-read reads `locals[slot]` directly instead of resolving
    /// the source name via `find_local_slot`. `None` when the source is not a
    /// resolvable local (keeps the by-name + env fallback).
    pub single_array_source_local: Option<u32>,
    /// When true, the loop body declares one or more routines (`sub`/`token`/…)
    /// at its top level. Such declarations are lexically scoped to the loop
    /// body in Raku: they are hoisted (visible before their textual position,
    /// via `RegisterSub` ops emitted at body start) and must NOT leak past the
    /// loop. The VM snapshots the routine registry before the loop and restores
    /// it after, but only when this flag is set — hot numeric loops (the common
    /// case, no nested `sub`) skip the snapshot entirely and pay zero cost.
    pub body_declares_routines: bool,
    /// When true, every item this loop yields is provably a bare VALUE with no
    /// container of its own — the iterable is a list built entirely out of
    /// literals (`for 1, 2`, `for <a b>`) or a `.keys` read. Raku aliases the
    /// implicit topic `$_` straight to such an item, so `$_ = ...` is
    /// X::AdHoc "Cannot assign to an immutable value" and `$_.VAR.^name` is the
    /// item's own type rather than `Scalar`.
    ///
    /// Deliberately a *provable* compile-time property rather than a runtime
    /// "is this a container?" test: mutsu stores real `Array`/`Hash` elements
    /// bare (see `todo/deep/element-itemization-lost-in-scalar-binding.md` /
    /// ADR-0040), so a runtime test would also mark genuinely writable element
    /// topics (`for @a[0..1]`, `for @a.map(...)`) read-only. A mixed list
    /// (`for 1, $a`) is judged item by item: see `source_has_bare_items`.
    pub source_items_are_bare: bool,
    /// The iterable is a list literal with at least one provably bare item
    /// (`for 1, $a`), so an item that arrives without a container has none: an
    /// `is rw` parameter refuses it (#23107).
    pub source_has_bare_items: bool,
    /// Whether the single named loop parameter is *sigilless* (`-> \v`).
    ///
    /// ADR-0045 slice 5 rejects an `is rw` / `<->` bind against a source whose
    /// items are provably bare values, at bind time, with raku's
    /// `X::Parameter::RW`. A sigilless parameter sets the same
    /// [`Self::do_writeback`] but must NOT take that rejection: raku binds
    /// `-> \v` to a bare item happily and only dies if the body *assigns*
    /// through it ("Cannot modify an immutable Int"). The parameter name alone
    /// cannot tell the two apart -- the AST stores `\v` as plain `"v"` -- so
    /// the compiler records the distinction here.
    pub param_sigilless: bool,
    /// Whether the single named loop parameter is `is raw`: an alias of the
    /// element's own container (a Proxy element runs its STORE on assignment),
    /// writable like `is rw` but neither a copy (`is copy`) nor written back,
    /// and not refused a value element (`for @values -> $p is raw`).
    pub param_raw: bool,
    /// The body provably cannot tell the implicit topic bound to an element's
    /// own container from a copy of its value (`compiler::for_topic_alias`), so
    /// a `for @a` over a real array skips promoting every element to a
    /// `ContainerRef` cell (#14495).
    pub topic_alias_unobservable: bool,
    /// What a `Failure` in place of the source does.
    pub failed_source: FailedSource,
    /// The only parameter is a positional slurpy (`-> *@a`, a block's own
    /// `@_`): it flattens or keeps the element by whether a container holds
    /// it, so the body gets a chunk array and never the bare element.
    pub lone_slurpy: bool,
}

impl ForLoopSpec {
    /// Whether the value handed to one iteration of the body is a *chunk array*
    /// of `arity` source elements rather than the bare source element.
    ///
    /// A signature with more than one parameter always gets an array, even at
    /// `arity == 1`: a trailing slurpy (`-> $a, *@rest`) makes rakudo consume
    /// exactly one element per iteration while the binder still reads `$a` out
    /// of slot 0 and hands the (empty) remainder to `*@rest`. Handing that
    /// binder a bare element instead would be ambiguous whenever the element is
    /// itself a list — `for (1,2),(3,4) -> $a, *@rest` must bind `$a` to the
    /// whole `(1,2)`, not to `1`.
    pub fn chunks_items(&self) -> bool {
        self.arity > 1 || self.multi_param_names.len() > 1 || self.lone_slurpy
    }
}

/// A typed mirror of `Stmt::MethodDecl` (ADR-0019 D3-2), built once by
/// [`CompiledMethodDecl::from_stmt`] instead of being re-destructured with a
/// 19-field pattern at each of the class-body, role-body, and augment
/// `method`/`submethod`-registration sites (`analysis-2026-09 §1.1`'s drift between
/// those three walkers is exactly what independently-drifted destructuring
/// produces — see the D3 scoping note above). `params: Vec<String>` is
/// dropped: every existing site already ignores it (the parameter names are
/// recomputed from `param_defs`), so mirroring it here would carry a field no
/// consumer reads. `name_expr` is kept only for its `is_some()` check — the
/// resolved runtime name itself comes from the D3-1 `method_name_chunks`
/// cursor, not from re-evaluating this field.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledMethodDecl {
    pub value_prototype: Option<Symbol>,
    pub name: Symbol,
    #[bincode(with_serde)]
    pub name_expr: Option<Expr>,
    #[bincode(with_serde)]
    pub param_defs: Vec<ParamDef>,
    #[bincode(with_serde)]
    pub body: Vec<Stmt>,
    pub multi: bool,
    pub is_rw: bool,
    pub is_raw: bool,
    pub is_private: bool,
    pub is_our: bool,
    pub is_my: bool,
    pub is_submethod: bool,
    pub return_type: Option<String>,
    pub is_default_candidate: bool,
    pub deprecated_message: Option<String>,
    #[bincode(with_serde)]
    pub handles: Vec<crate::ast::HandleSpec>,
    #[bincode(with_serde)]
    pub custom_traits: Vec<(String, Option<Expr>)>,
    pub is_export: bool,
    pub export_tags: Vec<String>,
    /// Whether this method carries Raku's `is hidden-from-backtrace` trait.
    pub is_hidden_from_backtrace: bool,
    /// Main-pass-compiled bytecode key for this method's body (ADR-0019
    /// D3-8a), keyed into the program's [`CompiledFns`] table exactly like a
    /// `sub`'s [`CompiledSubDeclPlan::compiled_routine_keys`]. `None` when
    /// the declaration has no statically-known name/package (a computed
    /// `method ::($name) {...}` or a class with a computed `::($n)` name) —
    /// those keep using the registration-time throwaway-compiler fallback
    /// (`compile_method_def_in_place_with_dist`). D3-8a only *populates*
    /// this field; nothing reads it yet (that is D3-8b/c's cutover).
    pub compiled_routine_key: Option<Symbol>,
    /// For a method the parser hoisted out of a nested block of the package
    /// body (`class C { do { method m { } } }`), the per-body index its
    /// in-block `Stmt::NestedMethodCapture` marker files the block's lexical
    /// capture under (`OpCode::CaptureNestedMethodEnv`).
    pub nested_capture_index: Option<u32>,
}

impl CompiledMethodDecl {
    /// Build a typed descriptor from a `Stmt::MethodDecl`. Panics on any
    /// other statement kind — every call site already matched on
    /// `Stmt::MethodDecl` before reaching here.
    pub fn from_stmt(stmt: &Stmt) -> CompiledMethodDecl {
        let Stmt::MethodDecl {
            value_prototype,
            name,
            name_expr,
            params: _,
            param_defs,
            body,
            multi,
            is_rw,
            is_raw,
            is_private,
            is_our,
            is_my,
            is_submethod,
            return_type,
            is_default_candidate,
            deprecated_message,
            handles,
            custom_traits,
            is_hidden_from_backtrace,
            is_export,
            export_tags,
            nested_capture_index,
            ..
        } = stmt
        else {
            unreachable!("CompiledMethodDecl::from_stmt called on a non-MethodDecl statement");
        };
        CompiledMethodDecl {
            value_prototype: *value_prototype,
            name: *name,
            name_expr: name_expr.clone(),
            param_defs: param_defs.clone(),
            body: body.clone(),
            multi: *multi,
            is_rw: *is_rw,
            is_raw: *is_raw,
            is_private: *is_private,
            is_our: *is_our,
            is_my: *is_my,
            is_submethod: *is_submethod,
            return_type: return_type.clone(),
            is_default_candidate: *is_default_candidate,
            deprecated_message: deprecated_message.clone(),
            handles: handles.clone(),
            custom_traits: custom_traits.clone(),
            is_export: *is_export,
            export_tags: export_tags.clone(),
            is_hidden_from_backtrace: *is_hidden_from_backtrace,
            compiled_routine_key: None,
            nested_capture_index: *nested_capture_index,
        }
    }
}

/// Where a flattened `given` ladder resumes after a `succeed` or `proceed`
/// that reached the range running it from a callee (ADR-22515 D4). Read only
/// when such a signal arrives.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct LadderCatch {
    /// The ladder's `GivenLeave`: a `succeed` resumes there with its value.
    pub end: u32,
    /// Each clause body's ip range and the ip of the next clause's test (or
    /// `end` after the last one), where a `proceed` from inside it resumes.
    pub clauses: Vec<LadderClause>,
}

/// One clause of a [`LadderCatch`].
#[derive(Debug, Clone, Copy, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct LadderClause {
    pub body_start: u32,
    pub body_end: u32,
    pub next: u32,
}

/// Payload of `OpCode::CaptureNestedMethodEnv`. Boxed to keep
/// `size_of::<OpCode>()` small.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct NestedMethodCaptureSpec {
    /// The per-package-body index shared with the hoisted method's
    /// `CompiledMethodDecl::nested_capture_index`.
    pub index: u32,
    /// The index of the first method hoisted from the same block; filed in
    /// the capture so the block's methods can share their writes.
    pub group: u32,
    /// The routines the enclosing blocks declare.
    pub routines: Vec<Symbol>,
}

/// Payload of `OpCode::RuntimeHasDecl`. A `has $.x` that reaches the VM (rather
/// than being collected declaratively by `register_class_decl`) arises from
/// mainline / EVAL'd source (e.g. `class Foo { BEGIN EVAL q[has $.x] }`), or
/// from a declaration nested inside a `sub`/`method`/control-flow block within
/// a class body (`class C { method m { has $!g = 3 } }`, #8441 gap 1) — that
/// case was already surfaced to the class's own composition by
/// `collect_nested_has_decl_stmts` (opcode.rs), so reaching it here is a
/// no-op, not a fresh declaration. At runtime the op checks whether a class is
/// currently being defined (`Interpreter::defining_class`): if so it registers
/// the attribute onto that class; otherwise, if `enclosing_class` already has
/// this exact attribute (the nested-declaration case above), it is a no-op;
/// otherwise it throws the pre-built `error` (`X::Attribute::NoPackage` or
/// `X::Attribute::Package`). Boxed to keep `size_of::<OpCode>()` small.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct RuntimeHasDeclSpec {
    pub decl: CompiledAttrDecl,
    /// The `X::Attribute::*` error to throw when this `has` runs outside a
    /// class-definition context.
    pub error: Value,
    /// The class/role/package this declaration's compiler was lexically
    /// compiling under (`Compiler::current_package` at the time this
    /// statement was compiled — "GLOBAL" for genuine mainline source). Used
    /// only to look up whether the attribute is already declared there; it is
    /// never itself a declaration target the way `Interpreter::defining_class`
    /// is.
    pub enclosing_class: String,
}

/// Slot marker in [`OpCode::LoadRegexClosure`]'s capture list: the captured
/// name has no local slot in the creating frame and must be read from `env`.
/// `GetCallerVar` depth meaning `CLIENT::<$x>`: the frame count to the nearest
/// caller in another package is resolved when the op runs
/// (`crate::runtime::Interpreter::client_frame_depth`).
pub const CLIENT_CALLER_DEPTH: u32 = u32::MAX;

/// Where the literal half of a call site's `literal_native_args` mask
/// starts: bit `i` marks a native argument, bit `16 + i` a literal one.
pub const LITERAL_MASK_SHIFT: u32 = 16;

/// The [`OpCode::ExistsIndexAdv`] flag of a subscript that also has `:delete`.
pub const EXISTS_THEN_DELETE: u32 = 1 << 12;
pub const NOT_A_LOCAL: u32 = u32::MAX;

/// Slot marker in [`OpCode::LoadRegexClosure`]'s capture list: a kebab-case
/// interpolated name (`$current-decimal`) that is not a local of the creating
/// frame. It is captured only when it resolves through a routine's persisted
/// outer-scope stores (an escaped `our sub`'s block lexical, a package-block
/// or compunit file-scope `my`) — never from `env`, whose same-named binding
/// the match must keep reading live (the prefix-only name scan in
/// `CompiledCode::regex_interpolated_var_names` exists for that reason).
pub const OUTER_STORE_ONLY: u32 = u32::MAX - 1;

/// Slot marker in [`OpCode::LoadRegexClosure`]'s capture list: `&name` is a
/// routine declared in the scopes around the literal, whose binding the regex's
/// code calls (`Compiler::regex_code_routine_captures`).
pub const LEXSUB_BINDING: u32 = u32::MAX - 2;

/// How a `when` clause's matcher was *written* at the call site.
///
/// A non-matching `when` evaluates to its failed comparison's falsy result
/// (`raku-doc/doc/Language/control.rakudoc`), and Rakudo's answer there is an
/// artifact of the *lowering* it chose for that particular matcher syntax, not
/// of the comparison's runtime result — `(Any ~~ 2)` written as an ordinary
/// expression is `Bool::False`, yet `given Any { when 2 {…} }` is `Int 0`.
/// Measured against Rakudo v2026.06 (ADR-0052 §2.4):
///
/// | matcher syntax | topic | Rakudo |
/// |---|---|---|
/// | literal type object (`when Str`, `when Nil`) | anything | `0` |
/// | literal constant (`when 2`, `when "y"`) | type object | `0` |
/// | literal constant | defined | `Bool::False` |
/// | anything else (`when $m`, `when /x/`, `when 1..2`, `when {…}`, `when CONSTANT`) | anything | `Bool::False` |
///
/// So the clause needs to know how its matcher was spelled; the runtime value
/// alone cannot tell `when Str` from `when $mt` (both are the `Str` type
/// object) nor `when 2` from `when C2` (both are `Int 2`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum WhenMatcherKind {
    /// A literal token (`when 2`, `when "y"`, `when Nil`): `Int 0` when either
    /// the matcher or the topic is a type object, `Bool::False` otherwise.
    Literal,
    /// A bare name (`when Str`, `when Foo`, `when C2`): `Int 0` only when the
    /// name resolved to a type object. A named `constant` reaches here too and
    /// is `Bool::False`, which is why this is not merged with `Literal`.
    BareName,
    /// Anything the source had to evaluate (a variable, a call, a regex, a
    /// range, a block): always `Bool::False`.
    Computed,
}

/// How [`OpCode::SetVarDynamic`] prepares a declaration's binding before its
/// initializer runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum DeclReset {
    /// Leave the binding alone: `state`, `our`, constants, and `@`/`%`
    /// declarations preserve their existing binding when an initializer fails.
    Keep,
    /// Seed a fresh `Any` only when the name has no binding yet, so closures
    /// created by the initializer can capture it. A loop body's steady state
    /// keeps the previous iteration's value until the initializer's store
    /// replaces it -- chosen by the compiler only where no code in the
    /// declaring block can run after a failed initializer (no CATCH, CONTROL
    /// or phaser there), so that value is never observable (#9537).
    SeedIfUnbound,
    /// As `SeedIfUnbound`, and also reset a binding the previous iteration of
    /// the enclosing loop left behind, so a failed initializer leaves `Any`
    /// for a CATCH/phaser (or a `try` expression) to observe.
    Fresh,
    /// As `Fresh`, and also replace an outer same-named binding: the new
    /// binding is in scope for its own initializer, and this one reads it
    /// (`my $*X = $*X + 1`, `my $x = do { $x }` -- #9770), so it must see a
    /// fresh `Any` rather than the binding it shadows. The parser marks such
    /// declarations (`__init_sees_self`).
    Shadow,
}

/// How `OpCode::DoBlockExpr` treats the bindings its body made, on exit.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum DoBlockIsolation {
    /// Nothing is reverted: a desugar's statements declare straight into the
    /// enclosing scope.
    None,
    /// The `"{...}"`-interpolation policy: the block's own scalar/array
    /// declarations revert, and so does every write to a special, internal
    /// or dynamic name; only writes to plain outer user variables and new
    /// hashes (the `:into(my %h := :{})` idiom) survive.
    Interpolation,
    /// A genuine source block (`do { }`, a labelled block, the inline
    /// `lazy`/`sink`/`quietly` blocks): exactly the block's own declarations
    /// revert, whatever their sigil, and every other write -- to an outer
    /// lexical, a dynamic variable, `$!`, `$/` -- persists (#9897).
    Lexical,
}

/// Which routines an [`OpCode::GetLexicalStash`] adds to the frame's baked
/// lexicals. Routines and imports are not compiler scope-frame entries (a
/// `use` installs them at run time), so the compiler records instead which
/// kind of pad the stash names.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum LexicalStashRoutines {
    /// A compunit's own root, a frame of an enclosing compilation, or a
    /// `LEXICAL::` view: every routine visible here by name.
    All,
    /// A nested block, or a routine/closure body's top-level pad, that imports
    /// nothing itself: no routine beyond the `&name` entries its own
    /// declarations put in the baked frame.
    None,
    /// A nested block or routine/closure body with a `use`/`import` of its
    /// own: the routines that block imported, read from its run-time import
    /// scope, which sits `skip` import scopes below the innermost one.
    OwnImports { skip: u32 },
    /// A keyed read (`MY::<$x>`) whose spec holds the key's own entry: that
    /// entry is the whole answer, so nothing else is added (#9171).
    Keyed,
}

/// The slot an [`OpCode::GetLexicalStash`] spec entry carries for a routine
/// the frame declares (as opposed to a variable: a slot, or -1 for an
/// env-only one). Its value is resolved by name as a routine.
pub const LEXICAL_STASH_ROUTINE_SLOT: i64 = -2;

/// A local-slot operand naming no slot (`OpCode::ContainerEqNamed`).
pub const NO_LOCAL_SLOT: u32 = u32::MAX;

/// The slot an [`OpCode::GetLexicalStash`] spec entry carries for the unit's
/// own `EXPORT` package (rakudo: `MY::<EXPORT>` at a unit's root that exports
/// anything, #13854).
pub const LEXICAL_STASH_EXPORT_SLOT: i64 = -3;

/// Which jump target of an [`OpCode::LoopExitGuard`] to patch.
#[derive(Debug, Clone, Copy)]
pub enum LoopExitGuardField {
    BodyEnd,
    ExitStart,
    End,
}

/// Whether a CONTROL handler has an arm for a kind of control exception, as
/// far as its source tells.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum ControlOffer {
    /// No arm matches it.
    #[default]
    Declines,
    /// An arm matches it, or the handler resumes whatever it gets.
    Takes,
    /// Only running the handler tells.
    Unknown,
}

/// See `control_offers` of [`OpCode::TryCatch`].
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub struct ControlOffers {
    /// For a `CX::Take`.
    pub take: ControlOffer,
    /// For a `CX::Emit`.
    pub emit: ControlOffer,
}

/// What an [`OpCode::MakeGather`] builds (ADR-11678 §2.3).
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum GatherMode {
    /// A plain `gather`: a `Seq` over `SeqSource::Gather`.
    Seq,
    /// A loop used as an expression (`do while`, `do loop`): a `Seq` of the
    /// iterations' values, which a `take` in the body passes by.
    Loop,
    /// `lazy for`: such a loop's coroutine `LazyList` itself, still lazy.
    LazyLoop,
}

/// Which by-name read an [`OpCode::GetLexFree`] stands for: the opcode it
/// replaced, and therefore the resolution its slow path runs.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum LexFreeKind {
    /// `GetGlobal`: a scalar (or sigilless / `&`) name.
    Scalar,
    /// `GetArrayVar`: an `@` name.
    Array,
    /// `GetHashVar`: a `%` name.
    Hash,
    /// `GetGlobal` of the term key of a sigil-less constant an enclosing
    /// scope declares (`my constant DAYS = ...` read from a module's subs):
    /// immutable, so the slot keeps whatever the first by-name read answered.
    Constant,
}

/// Bytecode operations for the VM.
/// [`OpCode::PackageScope`]'s `lexicals_idx` for a body with no lexicals to
/// re-bind.
pub const NO_PACKAGE_LEXICALS: u32 = u32::MAX;

/// A `LAST` or `QUIT` phaser of a `whenever` body, compiled as its own
/// closure (`OpCode::WheneverScope`). `body_idx` indexes `stmt_pool` (a
/// parameterless `Stmt::SubDecl`) and `cc_idx` `closure_compiled_codes`. A
/// `QUIT` callback receives the exception as its topic.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
pub struct WheneverPhaser {
    pub is_quit: bool,
    pub body_idx: u32,
    pub cc_idx: u32,
}

/// The declarator of a variable whose trait [`OpCode::ApplyVarTrait`]
/// applies: a `trait_mod:<is>` handler reads it as `$*SCOPE`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum VarDeclScope {
    My,
    Our,
    /// `our $x` with no initializer: the declaration read whatever the
    /// package variable held, so an `Any` there was never assigned.
    OurBare,
    State,
}

impl VarDeclScope {
    /// The declarator for a declaration's `is_our` / `is_state` flags.
    // Cost: O(1).
    pub fn of(is_our: bool, is_state: bool) -> Self {
        if is_our {
            Self::Our
        } else if is_state {
            Self::State
        } else {
            Self::My
        }
    }

    /// The declarator as written (`my`, `our`, `state`).
    // Cost: O(1).
    pub fn as_str(self) -> &'static str {
        match self {
            Self::My => "my",
            Self::Our | Self::OurBare => "our",
            Self::State => "state",
        }
    }
}

/// The control step a [`OpCode::VarTraitCtl`] performs around a lifted
/// variable-trait application (ADR-12131); the typed twin of
/// [`crate::ast::VarTraitOp`] with its strings in the constant pool.
#[derive(Debug, Clone, Copy, bincode::Encode, bincode::Decode)]
pub enum VarTraitCtl {
    /// Sets the declaration site and its owner type (constant indices), or
    /// clears it.
    Site(Option<(u32, u32)>),
    /// Replays the phasers of one kind filed under a site (both constant
    /// indices).
    Replay { site_idx: u32, kind_idx: u32 },
    /// Pushes the variable's value, if the slot has one.
    SeedStash,
    /// Pops the pushed value and restores it when it is defined.
    SeedRestore,
    /// Copies the custom descriptor of the static cell named by constant
    /// `from_idx` (its slot `from_slot`) onto the variable's container
    /// (ADR-20492 §5.4).
    CloneDescriptor {
        from_idx: u32,
        from_slot: Option<u32>,
    },
}

/// Which arguments of a call are certainly values without a container
/// (`f(1, $x + 1, :a(2))`), as its call site knows it: a slurpy of the callee
/// then holds the bare values (#23118).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub struct BareArgs {
    /// Every positional argument, of which there is at least one; none of them
    /// is an `Iterable`. A `*@x` is filled with them.
    pub positional: bool,
    /// Every named argument, of which there is at least one. A `*%x` is filled
    /// with them.
    pub named: bool,
}

impl BareArgs {
    pub const NONE: Self = Self {
        positional: false,
        named: false,
    };
}

/// What a call site knows statically about its arguments (`CallFunc`'s
/// `static_arg_types`): `NONE` for a call with a run-time-typed argument,
/// `STATIC` when every argument's type is known at compile time, and
/// `with_var_types(i)` when some argument is a typed variable: constant `i` is
/// an `Array` holding each positional argument's declared type (`Str`) or `Nil`
/// (#19071). Packed in a `u32` to keep the opcode small.
///
/// The top bit is a second compile-time fact about the site, its result's
/// use: set when the call's result is only an operand of an arithmetic or
/// numeric-comparison operator, which reads the value and never its
/// container ([`Self::with_value_only_result`], #20099).
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub struct StaticArgTypes(u32);

impl StaticArgTypes {
    pub const NONE: Self = Self(0);
    pub const STATIC: Self = Self(1);
    const VALUE_ONLY_RESULT: u32 = 1 << 31;
    const OWED_ARG_RESULT: u32 = 1 << 30;
    const OWED_ARG_CONSUMER: u32 = 1 << 29;
    const BARE_POSITIONALS: u32 = 1 << 28;
    const BARE_NAMEDS: u32 = 1 << 27;
    const TYPE_NAME_ARG: u32 = 1 << 26;
    const FACT_BITS: u32 = Self::VALUE_ONLY_RESULT
        | Self::OWED_ARG_RESULT
        | Self::OWED_ARG_CONSUMER
        | Self::BARE_POSITIONALS
        | Self::BARE_NAMEDS
        | Self::TYPE_NAME_ARG;

    // Cost: O(1).
    pub fn with_var_types(constant_idx: u32) -> Self {
        Self(constant_idx + 2)
    }

    // Cost: O(1).
    fn types(self) -> u32 {
        self.0 & !Self::FACT_BITS
    }

    // Cost: O(1).
    pub fn is_static(self) -> bool {
        self.types() != 0
    }

    // Cost: O(1).
    pub fn var_types_idx(self) -> Option<u32> {
        self.types().checked_sub(2)
    }

    /// The declared type of each positional argument (`None` for one that is
    /// not a typed variable), read from `code`'s constant pool; empty when no
    /// argument is a typed variable.
    // Cost: O(n), n = arguments.
    pub fn var_type_names(self, code: &CompiledCode) -> Vec<Option<String>> {
        let Some(i) = self.var_types_idx() else {
            return Vec::new();
        };
        match code.constants[i as usize].view() {
            crate::value::ValueView::Array(items, ..) => items
                .iter()
                .map(|v| match v.view() {
                    crate::value::ValueView::Str(s) => Some(s.to_string()),
                    _ => None,
                })
                .collect(),
            _ => Vec::new(),
        }
    }

    /// The same facts, with the site's result marked as read only for its
    /// value: a routine it calls may hand a parameter returned bare out
    /// without its read-only Scalar (`OpCode::ReadonlyParamCell`, #20099).
    // Cost: O(1).
    pub fn with_value_only_result(self) -> Self {
        Self(self.0 | Self::VALUE_ONLY_RESULT)
    }

    // Cost: O(1).
    pub fn value_only_result(self) -> bool {
        self.0 & Self::VALUE_ONLY_RESULT != 0
    }

    /// The same facts, with the site's result marked as a positional
    /// argument of the enclosing call: a routine it calls may hand a
    /// parameter returned bare out as owing its read-only Scalar, which the
    /// enclosing call pays unless it binds the argument by value (ADR-20111).
    // Cost: O(1).
    pub fn with_owed_arg_result(self) -> Self {
        Self(self.0 | Self::OWED_ARG_RESULT)
    }

    // Cost: O(1).
    pub fn owed_arg_result(self) -> bool {
        self.0 & Self::OWED_ARG_RESULT != 0
    }

    /// The same facts, with the site marked as one whose positional
    /// arguments include results of [`Self::with_owed_arg_result`] sites, at
    /// the positions `CompiledCode::owed_arg_mask` lists (ADR-20111).
    // Cost: O(1).
    pub fn with_owed_arg_consumer(self) -> Self {
        Self(self.0 | Self::OWED_ARG_CONSUMER)
    }

    /// The same facts, with what the site knows of its arguments' containers.
    // Cost: O(1).
    pub fn with_bare_args(self, bare: BareArgs) -> Self {
        let mut bits = self.0;
        if bare.positional {
            bits |= Self::BARE_POSITIONALS;
        }
        if bare.named {
            bits |= Self::BARE_NAMEDS;
        }
        Self(bits)
    }

    // Cost: O(1).
    pub fn bare_args(self) -> BareArgs {
        BareArgs {
            positional: self.0 & Self::BARE_POSITIONALS != 0,
            named: self.0 & Self::BARE_NAMEDS != 0,
        }
    }

    /// The same facts, with the site's only argument marked as a written type
    /// name (`Int(Any)`): calling a type with one names a coercion type,
    /// where a type object from anywhere else is coerced (#23323).
    // Cost: O(1).
    pub fn with_type_name_arg(self, yes: bool) -> Self {
        Self(self.0 | if yes { Self::TYPE_NAME_ARG } else { 0 })
    }

    // Cost: O(1).
    pub fn type_name_arg(self) -> bool {
        self.0 & Self::TYPE_NAME_ARG != 0
    }

    // Cost: O(1).
    pub fn owed_arg_consumer(self) -> bool {
        self.0 & Self::OWED_ARG_CONSUMER != 0
    }
}

/// What [`OpCode::AssignThroughTargets`] finds on the stack.
#[derive(Debug, Clone, Copy, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum ThroughSource {
    /// `[targets, result] → [result]`: a hyper operator.
    Hyper,
    /// `[targets, result, right] → [slots]`: a compound hyper operator whose
    /// right side sets the length (`«+=«`) and may cycle the targets, each
    /// step applying the operator to the updated slot.
    Cycled(Symbol),
    /// `[targets, results, mutated] → [results]`: `X` or `Z`.
    Meta,
}

/// How [`OpCode::CheckCodeVarValue`]'s value reaches the variable.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum CodeVarStore {
    Assign,
    Bind,
    Constant,
}

/// The parts of a list assignment to targets only the run time can size
/// ([`OpCode::ListAssignStep`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum ListAssignStep {
    /// `[target, index] → [index, width]`: the subscript with its `*` and
    /// Ranges settled for `target`, as a list, and how many elements it
    /// selects.
    Width { is_positional: bool },
    /// `[list] → [list]`: the values, read before any target is written. A
    /// lazy list stays as it is.
    Snapshot,
    /// `[list, width] → [rest, values]`: the values of a target of `width`
    /// past the first `offset`, and what follows them.
    Take { offset: u32 },
}

/// What [`OpCode::HeldCells`] makes of an Array.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
pub enum HeldCells {
    /// Nothing: only the elements of a `Buf` are wanted.
    Buf,
    /// A Seq of the element cells, read as the Array is iterated.
    Seq,
    /// The same, with a `Buf` left as it is.
    ArraySeq,
    /// A List of them.
    List,
    /// The same, with a `Buf` left as it is.
    ArrayList,
}

#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum OpCode {
    // -- Typed IR (TRIR) calls --
    /// ADR-0110 §3.3: call a statically resolved TRIR routine whose arguments
    /// are all plain caller lexicals. `site` indexes
    /// [`CompiledCode::trir_call_sites`]; the opcode takes NOTHING from the
    /// operand stack, because the arguments are read from the caller's frame
    /// slots directly — the whole of a `nom-ws($text, $pos)` call site, which
    /// is otherwise seven opcodes ending in a by-name `CallFunc`.
    ///
    /// `arg_sources_idx` is the SAME argument-source table the `CallFunc` this
    /// replaces would have carried, and it is not optional bookkeeping: the
    /// post-compile analyses read it to learn that these locals reach a call
    /// (`own_call_arg_sources`), which is what stops a closure over one of
    /// them from capturing it by value and missing an `is rw` writeback.
    /// Dropping it made exactly that closure report the pre-call value.
    CallTrir {
        site: u32,
        arg_sources_idx: Option<u32>,
    },
    // -- Constants --
    /// Push a constant-pool entry. Stack: `[] → [value]`.
    ///
    /// The operand indexes `CompiledCode::constants`; the entry is cloned, so
    /// the pool itself is never mutated. Emitted for every compile-time literal
    /// (`42`, `"str"`, `1.5`, a type-object term)
    /// and for the synthetic values the compiler needs on the stack (names
    /// passed to helper calls, default arguments). A literal `Nil`, `True` or
    /// `False` has its own constant-free op instead ([`Self::LoadNil`],
    /// [`Self::LoadTrue`], [`Self::LoadFalse`]).
    LoadConst(u32),
    /// Load a regex literal as the closure it is.
    ///
    /// A regex is a `Code` object, so every evaluation mints a fresh payload
    /// (`Value::fresh_regex_code_object`): two evaluations of one literal are
    /// not `===`, while every alias of one value is. Every regex literal in
    /// value position loads through this op, never through `LoadConst`.
    ///
    /// A Raku regex closes over the scope it was written in, but mutsu stores a
    /// regex as a pattern string, so code embedded in the pattern (`{ … }`,
    /// `<?{ … }>`, `:my`/`:let` initializers) would otherwise resolve its free
    /// variables against whatever env is live at *match* time — losing them
    /// whenever the regex is stored and matched from another frame. This op
    /// snapshots those lexicals out of the creating frame and attaches them to
    /// the value (`Value::RegexCaptured`, which still views as a plain Regex).
    ///
    /// `captures` pairs each capture's env key (`$x` -> `x`, `@x`/`%x`/`&x`
    /// keep their sigil) with its local slot in the creating frame, or
    /// [`NOT_A_LOCAL`] when the name is only reachable through `env`.
    ///
    /// `topic` is `Some(slot)` when the literal's value escapes (`{ /foo/ }`,
    /// `my $r = /foo/`): the creating frame's `$_` (its local `slot`, by
    /// value, or `env`'s container cell when [`NOT_A_LOCAL`]) is captured onto
    /// the value so `Regex.Bool` matches against the regex's lexical topic
    /// (`crate::value::RegexClosure::topic`).
    LoadRegexClosure {
        const_idx: u32,
        topic: Option<u32>,
        captures: Arc<Vec<(Symbol, u32)>>,
    },
    /// Push `Nil`. Stack: `[] → [Nil]`.
    ///
    /// Emitted for a literal `Nil`, and as the compiler's filler wherever a
    /// construct in value position produced no value (an inlined block whose
    /// last statement is not an expression, a discarded block result).
    LoadNil,
    /// Push `Bool::True`. Stack: `[] → [True]`. Emitted for a literal `True`
    /// and for an absent loop condition (`loop { }`, `loop (;;) { }`).
    LoadTrue,
    /// Push `Bool::False`. Stack: `[] → [False]`. Emitted for a literal
    /// `False`.
    LoadFalse,
    /// Pop (regex-with-adverbs value, position), clone the value with its
    /// `:pos(N)` anchor set to the position (coerced to `Int`, `None` if that
    /// fails), and push the patched value. Emitted for `m:p(EXPR)/.../` /
    /// `m:pos(EXPR)/.../` when `EXPR` is not a compile-time literal — see
    /// `Expr::MatchRegexDynamicAdverbs`.
    PatchRegexAdverbPos,
    /// Same as `PatchRegexAdverbPos`, but for the `:continue(N)` / `:c(N)`
    /// search-from position.
    PatchRegexAdverbContinue,
    /// Pop (regex-with-adverbs value, `:nth` value), clone the value with its
    /// `:nth` argument set, and push it. Emitted for every `m:nth(EXPR)/.../`
    /// (and `:1st`, `:2nd`, ...): the argument is an expression evaluated
    /// where the match runs — see `Expr::MatchRegexDynamicAdverbs`.
    PatchRegexAdverbNth,
    /// Same as `PatchRegexAdverbNth`, for the `:x(EXPR)` argument.
    PatchRegexAdverbX,

    // -- Variables --
    /// Read a lexical by its local slot. Stack: `[] → [value]`.
    ///
    /// The operand indexes the frame's `locals` (and `CompiledCode::locals`
    /// for the slot's name). Emitted for every variable the compiler resolved
    /// to a slot of the current frame: `my $x`/`@a`/`%h`, parameters, loop
    /// variables, sigilless bindings, `$!attr` inside a method.
    ///
    /// The pushed value is the slot's *contents*: a `ContainerRef` cell
    /// (`:=` alias, closure-shared lexical) or a `Proxy` is read through, a
    /// lazy thunk is forced, and a deferred `HashEntryRef` bind token is
    /// resolved to the element's current value (see [`Self::GetLocalRaw`] and
    /// [`Self::GetLocalDeferred`] for the two readers that keep those). A slot
    /// that still holds `Nil` falls back to `env` by name. A fast path
    /// takes a plain `clone()` of the slot when none of those cases can apply
    /// (#8332).
    GetLocal(u32),
    /// Fused `GetLocal(slot); MetaAssignIdentity(identity)` (emit-time peephole,
    /// same shape as `SetLocalDecl`). `$i += 1` on a local is the single most
    /// common compound assignment, so the metaop's identity seed must not cost
    /// it an extra dispatch.
    GetLocalMetaAssign {
        slot: u32,
        identity: crate::token_kind::MetaAssignIdentity,
    },
    /// `$local ~= <rhs>` as ONE instruction: the fused form of
    /// `GetLocalMetaAssign{slot, EmptyStr}; <rhs>; Concat; SetLocal(slot)`,
    /// with the RHS already evaluated and on the stack.
    ///
    /// The fusion exists for ownership, not for dispatch count (#8695). The
    /// unfused sequence reads the accumulated string onto the stack first, so
    /// the buffer is held twice (slot + stack) by the time `Concat` runs, and
    /// concatenation can only ever build a fresh string — O(len) per append,
    /// O(n²) for the whole accumulation. Reading the slot *after* the RHS, and
    /// moving the value out of it rather than cloning, leaves the append the
    /// buffer's only holder, so it can grow in place.
    ///
    /// Reading the LHS after the RHS is also what rakudo does: `$s ~= f()`
    /// where `f` assigns to `$s` answers with `f`'s write in rakudo, and with
    /// the pre-call value in mutsu's unfused sequence (measured, 2026-09-18).
    ///
    /// The `bool` is `true` for the METAOP_ASSIGN spelling (`$s ~= rhs`),
    /// whose general path seeds an undefined LHS with `''` silently, and
    /// `false` for the literal re-assignment `$s = $s ~ rhs` (#9141), whose
    /// general path is a plain `Concat` (warning on an undefined LHS). The
    /// in-place fast path only ever sees a defined `Str`, where the two agree.
    ConcatAssignLocal(u32, bool),
    /// Like GetLocal but does NOT resolve HashEntryRef values.
    /// Used by `=:=` to compare raw container references.
    GetLocalRaw(u32),
    /// Store the popped value into a compiler temporary's local slot as is.
    /// Stack: `[value] -> []`.
    ///
    /// A raw replace: the slot belongs to a compiler temporary that nothing
    /// reaches by name (the once-evaluated condition of a `with`), so none of
    /// [`Self::SetLocal`]'s user-variable semantics apply -- no Scalar
    /// itemization, no Proxy FETCH, no readonly/type checks, no env mirror.
    SetLocalRaw(u32),
    /// The subscript-chain read of a local: the full `GetLocal` resolution
    /// (binding aliases, shared/atomic storage, env container adoption, lazy
    /// thunks, `ContainerRef` deref) EXCEPT that a deferred `HashEntryRef` bind
    /// token is pushed as-is instead of being resolved to its current value.
    ///
    /// Emitted for the target of a subscript compiled in container mode (a `:=`
    /// bind RHS, or a `return-rw` operand): `my $x := %h<a>; my $y := $x<b>` and
    /// `sub f(\c) is rw { return-rw c<b> }` called with a not-yet-existent
    /// `%h<a>` both need the token itself, so `IndexAutovivifyLazy` can extend
    /// its path and the eventual write autovivifies the whole chain. Resolving
    /// it to `Any` (what a value read correctly does) severs the chain.
    /// Unlike `GetLocalRaw` this keeps the env fallback, which a method frame's
    /// parameter slot depends on.
    GetLocalDeferred(u32),
    /// [`Self::GetGlobal`] for a by-name dynamic (`$*p`) that keeps a deferred
    /// `HashEntryRef` bind token unresolved, the by-name twin of
    /// [`Self::GetLocalDeferred`]: `$*p := $*p<k>` in a routine that did not
    /// declare `$*p` walks the caller's binding one key at a time.
    // Cost: O(d) on a hit, d = env tiers walked, like `GetGlobal`.
    GetGlobalDeferred(u32, ByNameReason),
    /// Load a scalar variable's container for `take-rw`.  A plain scalar is
    /// promoted to a shared cell in its authoritative store; an already-bound
    /// scalar keeps its existing cell.  Ordinary reads must continue to
    /// decontainerize, so this is deliberately a distinct lvalue opcode.
    GetScalarContainer {
        name_idx: u32,
        local_idx: Option<u32>,
    },
    /// Assign to a lexical by its local slot. Stack: `[value] → []`.
    ///
    /// The operand is the local slot, as for [`Self::GetLocal`]. Emitted for
    /// assignment to, and initialization of, a slot-resolved variable (a loop
    /// variable, a `my` whose declaration markers were not fused into
    /// [`Self::SetLocalDecl`], compiler temporaries).
    ///
    /// This is an *assignment*, not a bind: an `@`/`%` target coerces the
    /// value into a fresh Array/Hash (list assignment), a typed variable is
    /// type-checked, an existing `ContainerRef` cell or tied container
    /// (`my %h is Foo`) is written through rather than replaced, and a
    /// read-only binding raises `X::Assignment::RO`. The one-shot context
    /// flags set by the `Mark*Context` ops right before it (bind, constant,
    /// declaration, shaped declaration) are consumed here. A `state` slot's
    /// new value is published to the state store.
    SetLocal(u32),
    /// `SetLocal` fused with the declaration markers that always precede it in a
    /// `my $x = <expr>` (ADR-0006 §2.3 peephole): `MarkExplicitInitializerContext`
    /// (only when `explicit_init`) + `MarkVarDeclContext` + `SetLocal(slot)`.
    /// Three dispatches per declaration collapse into one; the VM sets the same
    /// two context flags before running the identical `SetLocal` body, so the
    /// semantics are unchanged. Fusion happens in `emit()`, which can only see —
    /// and therefore only ever rewrite — a marker pair it just emitted itself.
    ///
    /// `typechecked` is set when the declaration's own `TypeCheck` /
    /// `TypeCheckBind` immediately precedes the markers. The store then trusts
    /// the mark that check sets when it fully matched the value against the
    /// declared type, and does not match it a second time (a `where` block or
    /// subset predicate runs once per assignment, as in Rakudo). A check that
    /// took a narrower path (a native type, a Proxy bind) sets no mark, so the
    /// store still matches.
    SetLocalDecl {
        slot: u32,
        explicit_init: bool,
        typechecked: bool,
    },
    /// `our $x = <expr>` for a plain non-native scalar (no `:=` bind, no
    /// container sigil, not a `constant`): installs ONE shared
    /// `ContainerRef` cell under the lexical local slot, the bare env name,
    /// and the package-qualified name (`qualified_idx`) — see
    /// `Interpreter::exec_declare_our_scalar_op`. `our $x` and `$Pkg::x` (or
    /// `$GLOBAL::x` at file scope) then name the SAME container, so a write
    /// through either name is visible through the other via the existing
    /// generic `ContainerRef` read/write-through chokepoints (`GetLocal`/
    /// `SetLocal`/`GetGlobal`/`SetGlobal`) — no bespoke sync code needed.
    /// Replaces the old two-store `Dup; SetLocalDecl(slot); SetGlobal(q)`
    /// sequence for exactly this case. `constraint_idx` names this declaration's
    /// own scalar constraint, if any; caller metadata cannot supply one.
    /// Native, aggregate, constant and bound declarations keep their existing
    /// store sequence.
    DeclareOurScalar {
        slot: u32,
        qualified_idx: u32,
        constraint_idx: Option<u32>,
    },
    /// Ahead of the stores of a plain `our @x` / `our %x` declaration: when an
    /// earlier declaration of the package variable `qualified_idx` left its
    /// container, the slot takes that one and, with `assign`, the initializer
    /// is assigned to it, so every name of the variable keeps naming one
    /// container. Pushes whether the stores are still to run, for the
    /// `JumpIfFalse` over them.
    /// Stack: `[value] → [False]`, or `[value] → [value, True]`.
    RedeclareOurContainer {
        slot: u32,
        qualified_idx: u32,
        assign: bool,
    },
    /// The bind-source tag of a package-qualified scalar (`my $x := $Pkg::y`,
    /// #13941), in place of [`Self::WrapVarRef`]. Pops the value the read
    /// pushed; when the package variable lives in a shared `ContainerRef`
    /// cell (`DeclareOurScalar`), pushes that cell raw, so the bind aliases it
    /// with no by-name source; otherwise behaves as `WrapVarRef` with no slot.
    /// Stack: `[value] → [cell | varref]`.
    WrapPackageVarRef { name_idx: u32 },
    /// Read a variable by name. Stack: `[] → [value]`.
    ///
    /// The operand is the constant-pool index of the variable's env key
    /// (scalars without their `$` sigil: `$x` is `x`, `$*OUT` is `*OUT`).
    /// Emitted for every variable read the compiler could not resolve to a
    /// slot of the current frame: dynamic variables (`$*x`, always by name so
    /// a callee's write is seen), compile-time variables (`$?PACKAGE`,
    /// `$?FILE`), package-qualified and `our` variables (`$Foo::x`), and free
    /// variables of a closure that were not given an upvalue
    /// ([`Self::GetUpvalue`]).
    ///
    /// This is the slow, general lookup: besides `env` it consults, in order,
    /// the magic names (`$?CALLER::LINE`, `$*THREAD`), atomic variables,
    /// sigilless-attribute cells, anonymous `state` storage, package-block
    /// lexicals and escaping-`our` captures, and finally the default for an
    /// undeclared name. A plain `env` hit is served by a fast path.
    GetGlobal(u32, ByNameReason),
    /// Read a captured read-only scalar free variable by index from this frame's
    /// upvalue array (`self.upvalues`). Emitted in place of `GetGlobal` for a
    /// closure's read-only plain-scalar free variables (see
    /// `CompiledCode::compute_upvalues`). `index` indexes `upvalue_syms` / the
    /// runtime upvalue array; a `ContainerRef` upvalue is auto-dereferenced.
    /// `name_idx` is the original name constant: when `index` is out of range for
    /// the live `self.upvalues` (a non-standard execution path — control handler,
    /// phaser, nested-register run — that did not install this closure's upvalue
    /// array), execution falls back to a `GetGlobal(name_idx)` env lookup. Env is
    /// retained as the capture source, so the fallback is always correct.
    GetUpvalue { index: u32, name_idx: u32 },
    /// [`Self::GetUpvalue`] in place of a [`Self::GetGlobalDeferred`]: a
    /// captured scalar that holds nothing yet is read as its container, at
    /// which the following subscript roots a deferred element (#23307).
    GetUpvalueDeferred { index: u32, name_idx: u32 },
    /// Assign the value on top of the stack to a captured plain-scalar free
    /// variable through the shared cell this frame's upvalue array holds at
    /// `index` (ADR-18244 stage B, #18274). Emitted in place of
    /// `SetGlobal(name_idx)` by `CompiledCode::compute_upvalues`. When the
    /// entry is not a cell, or the store needs any of the by-name store's
    /// special handling (a bind, a typed or aliased name, a non-inert
    /// payload), it runs exactly as `SetGlobal(name_idx)`. Stack:
    /// `[value] → []`.
    SetUpvalue { index: u32, name_idx: u32 },
    /// A named sub's read of a free variable its declaring scope aliases per
    /// activation (ADR-0114), through a hidden local `slot` of the sub's own
    /// frame (ADR-18244 stage B, #18274).
    ///
    /// The slot starts each call empty. The first read resolves the name
    /// exactly as the by-name opcode `kind` names does, then stores the alias
    /// cell the resolution provably answered from into the slot; later reads
    /// of the call load the cell. A slot whose name did not resolve to such a
    /// binding is marked so the call stops trying. `name_idx` is the name
    /// constant, as for the by-name opcodes. See `vm_lexsub_free_slot.rs`.
    GetLexFree {
        slot: u32,
        name_idx: u32,
        kind: LexFreeKind,
    },
    /// [`Self::GetLexFree`] of a scalar in place of a
    /// [`Self::GetGlobalDeferred`]: a variable that holds nothing yet is read
    /// as its container (#23307).
    GetLexFreeDeferred { slot: u32, name_idx: u32 },
    /// Load `self` from the captured environment for a `$.attr` accessor.
    /// Raises X::Syntax::NoSelf (the operand is the constant index of the
    /// accessor's display name, e.g. `$.a`) when `self` is unavailable.
    GetSelfOrNoSelf(u32),
    /// Assign to a variable by name. Stack: `[value] → []`.
    ///
    /// The operand is the constant-pool index of the env key, spelled as for
    /// [`Self::GetGlobal`]. Emitted for assignment to every variable that is
    /// not slot-resolved (dynamic, `our`, package-qualified, anonymous `$`
    /// state) and for compiler temporaries kept in `env`.
    ///
    /// Like [`Self::SetLocal`] it is an assignment: `@`/`%` names coerce the
    /// value into an Array/Hash ([`Self::SetGlobalRaw`] is the variant that
    /// does not), and it consumes the pending bind/scalar-bind context flags.
    /// A bare free variable that the compiler auto-qualified with the current
    /// package (`$x` inside `grammar G` compiles to `G::x`) is redirected to
    /// the captured outer lexical when no such package variable exists.
    SetGlobal(u32, ByNameReason),
    /// Like SetGlobal but skips @/% coercion (used for `constant @x` / `constant %x`,
    /// and for an `our` aggregate that already holds its coerced container).
    ///
    /// `constant` marks a `constant` declaration's package publication. Its
    /// binding never changes after the declaration, so when a module's mainline
    /// publishes a package-qualified constant it goes to the package-symbol
    /// table only, never to the frame env or the cross-thread shared store
    /// (ADR-0084, ADR-12529 phase 1).
    SetGlobalRaw {
        name_idx: u32,
        constant: bool,
        reason: ByNameReason,
    },
    /// Store a compiler-internal call-site temporary into the frame env under
    /// its pre-interned name. Stack: `[value] -> []`.
    ///
    /// A raw replace: the temp is compiler-internal, so none of
    /// [`Self::SetGlobal`]'s user-variable semantics (readonly/type/strict
    /// checks, `our`/shared-store mirroring, write-through into a cell a
    /// previous execution left there) apply.
    SetCallTemp(u32),
    /// Read a call temporary without dereferencing its lvalue payload. This is
    /// used when a compiler-generated temporary carries a `ContainerRef` or a
    /// deferred `HashEntryRef` into another bind operation. Stack: `[] -> [raw]`.
    GetCallTempRaw(u32),
    /// Verify that a dynamic variable (`$*x` / `@*x` / `%*x`) is in scope before a
    /// genuine assignment to it. Throws X::Dynamic::NotFound when it was never
    /// declared (`my $*x`) nor is a built-in dynamic var. Emitted only for plain
    /// `Stmt::Assign` / `Expr::AssignExpr` to a `*`-twigil name (NOT for param
    /// binding, element auto-viv, or `my` declarations). Operand: constant index
    /// of the assignment target name (sigil-stripped, e.g. `*PATH` / `%*OPTS`).
    CheckDynamicVarDeclared(u32),
    /// Load the value of an `our`-scoped variable from the persistent our_vars store.
    /// Falls back to Nil if not found. Used for `our` redeclarations without initializer.
    GetOurVar(u32),
    /// Check the value about to be stored into an untyped `&` variable, which
    /// holds a Callable (`my &f = 5` dies). A `Nil` an assignment stores
    /// becomes what the variable resets to. Emitted only where the compiler
    /// does not see that the value is code.
    CheckCodeVarValue { name_idx: u32, store: CodeVarStore },
    /// Coerce top-of-stack value to a List (ArrayKind::List).
    /// Used for `constant @x = ...` where the @-sigil should produce a List, not an Array.
    CoerceToList,
    /// Turn a top-of-stack `Seq` into a List; any other value is left alone.
    /// Used by the unrolled `LHS xx N`, whose repetitions are Lists, not Seqs.
    SeqToList,
    /// Turn a top-of-stack List (not an Array) into a `Seq` of the same
    /// elements; any other value is left alone. Used by the unrolled
    /// `LHS xx N`, whose result is a Seq built from `MakeArray`'s List.
    ListToSeq,
    /// Answer a MOP macro (`.WHAT`, `.HOW`, ...) on the top-of-stack value,
    /// replacing it (ADR-22082 D1). Not a method call: it neither consults the
    /// receiver's methods nor autothreads a `Junction`.
    MopMacro(MopMacroKind),
    /// Mark that the next SetLocal should treat the value as a constant
    /// (skip @/% container coercion). Similar to MarkBindContext.
    MarkConstantContext,
    /// Mark that the next SetLocal came from an explicit initializer (`= expr`).
    MarkExplicitInitializerContext,
    /// Mark that the next SetLocal is from a `my` VarDecl (allows overwriting
    /// immutable Blob containers when the local slot is reused in a loop).
    MarkVarDeclContext,
    /// Mark that the next SetLocal declares a *shaped* (fixed-dimension) array
    /// (`my @a[5]`, `my int @a[3;3] = ...`). The shape comes from the declaration
    /// itself, so SetLocal must KEEP it (unlike `my @u = @shaped`, which copies
    /// values and drops shaped-ness).
    MarkShapedDeclContext,
    /// Precedes the store (`SetLocal`/`SetGlobal`) of an `@`/`%` declaration
    /// that carries a type-named `is` trait, and sets the `TRAIT_INIT` mark that
    /// store consumes. `SetLocal`'s Array/Hash coercion erases the RHS's
    /// original shape (`= 'x'` and `= ('x',)` both land as a 1-element Array),
    /// but Raku's custom-container protocol hands `STORE` the RHS *as written*.
    ///
    /// With `keep_raw`, the initializer is also left on the stack under the
    /// value the store pops (`[v] → [v, v]`): the one `ApplyVarTrait` with
    /// `raw_init` set takes it from there. The compiler sets `keep_raw` only
    /// when it emits that consumer, so the copy never outlives its declaration.
    /// A `Seq` both of them read keeps its elements; `hash` (a `%` variable)
    /// says whether the store iterates an itemized one.
    ///
    /// `trait_name_idx` is the constant naming the first type-named trait. When
    /// a user class or role ties a `%` variable, its `STORE` alone reads the
    /// initializer, so the store gets an empty hash (`[v] → [v, {}]`): a list
    /// that is no list of pairs (`my %b is MyBag = <a a b>`) must not be
    /// coerced to a Hash first.
    StashVarDeclInit {
        keep_raw: bool,
        hash: bool,
        trait_name_idx: u32,
    },
    /// Register a variable's declared type constraint. Stack: `[] → []`.
    ///
    /// Emitted before the store of a typed declaration that is not scoped to
    /// a frame or block: `our` variables, dynamics (`my Int $*x`), an
    /// anonymous `my T $`, package-qualified names, and mainline
    /// declarations outside any block (`my Int $x` at file scope). Also
    /// emitted around an expression-position declaration, to clear a stale
    /// constraint and to re-tag the stored value. It writes both the
    /// env-scoped and the global name-keyed constraint stores; the
    /// constraint is recorded under the variable's name so later
    /// assignments are checked against it; an `@`/`%` container currently
    /// bound to the name is tagged with its element type (so it reports
    /// `Array[Int]`), and a scalar that still holds `Nil` is seeded with the
    /// type object (`my Int $x; say $x` prints `(Int)`). A user type named
    /// unqualified inside a package is resolved to its package-qualified
    /// name first.
    ///
    /// See [`Self::SetVarTypeScoped`] for the routine-body form and
    /// [`Self::SetVarTypeHoisted`] for the block-entry pre-registration.
    SetVarType {
        /// Constant-pool index of the variable name, with its sigil.
        name_idx: u32,
        /// Constant-pool index of the constraint's spelling (`Int`,
        /// `Array[Str]`, `Int:D`, a captured `::T`). The empty string CLEARS
        /// the name's constraint: an untyped expression-position declaration
        /// emits it to drop a stale one left by an unrelated earlier lexical.
        tc_idx: u32,
    },
    /// [`Self::SetVarType`] for a scalar `my`/`state` declaration LEXICALLY
    /// INSIDE a routine: registers the constraint in the env-scoped
    /// `__mutsu_type::` metadata ONLY (exactly like a typed parameter) and
    /// does not tag a same-named env value with container metadata. The env
    /// entry dies with the routine frame (and travels with a captured closure
    /// env), so the constraint cannot leak onto a same-named variable in
    /// another frame
    /// (`news/2026-09/type-constraint-global-side-table-retired.md`).
    SetVarTypeScoped { name_idx: u32, tc_idx: u32 },
    /// The block-entry PRE-registration of a `my TYPE $x` that appears later in
    /// the same block (`Compiler::hoist_typed_var_decls`), implementing Raku's
    /// "declarations are in effect at block start" rule. `scoped` selects the
    /// same registration store [`Self::SetVarTypeScoped`] / [`Self::SetVarType`]
    /// would.
    ///
    /// It differs from both in being **value-neutral**: the declaration has not
    /// run, so its container/scalar does not exist yet and whatever is bound to
    /// the name right now belongs to an ENCLOSING scope. Stamping that value —
    /// seeding a Nil scalar with the type object, or writing `value_type` onto
    /// the bound `ArrayData`/`HashData` — mutates the outer variable, and the
    /// block-exit metadata restore cannot undo a write to the value itself
    /// (`sub f { my @a; if True { my Int @a } ; @a.push("x") }` started
    /// rejecting the outer push). So this op registers the constraint and
    /// nothing else, except for seeding a name that is not bound at all — the
    /// case the hoist exists for, where the declaration is the only binding
    /// (roast S04-declarations/my-6e.t "unreached declaration in effect at
    /// block start").
    SetVarTypeHoisted {
        name_idx: u32,
        tc_idx: u32,
        scoped: bool,
    },
    /// Pop a value and bind it as the topic `$_`. Stack: `[value] → []`.
    ///
    /// Writes `env`'s `_` key (the topic's env key has no sigil) and
    /// remembers the value as the last topic. Emitted by the `andthen` /
    /// `orelse` / `notandthen` chains, which topicalize their left operand
    /// for the right one, and at the end of a compunit whose body needed an
    /// implicit `try` (for a mainline `CATCH`/`CONTROL`), to hand the body's
    /// value on as the topic. Usually bracketed by [`Self::SaveTopic`] /
    /// [`Self::RestoreTopic`].
    SetTopic,
    /// Read the active pointy `given`/`with` topic for its synthetic parameter
    /// declaration, independently of the enclosing `$_`. Stack: `[] → [topic]`.
    ///
    /// The compiler emits this only for that declaration; the matching topic is
    /// held in the runtime's scoped `given_pointy_topic_values` stack.
    ///
    /// `must_hold` names a writable parameter whose topic always hands over
    /// its container when it has one: a bare value is refused
    /// (`X::Parameter::RW`).
    GetGivenPointyTopic { must_hold: Option<u32> },
    /// Save the current `$_` onto the interpreter's topic save stack.
    /// Stack: `[] → []`.
    ///
    /// Reads `env`'s `_` (`Nil` when unset). Paired with
    /// [`Self::RestoreTopic`], which must run on every path out of the
    /// region, so that a [`Self::SetTopic`] inside it does not leak the
    /// rebound topic to the enclosing scope. Emitted by `andthen`, `orelse`
    /// and `notandthen`.
    SaveTopic,
    /// Pop the topic save stack back into `$_`. Stack: `[] → []`.
    ///
    /// The closing half of [`Self::SaveTopic`]; a no-op when the save stack
    /// is empty.
    RestoreTopic,
    /// Enter a pointy-topic scope (`if COND -> $_`, `with COND -> $_`): save the
    /// current `$_` and `topic_source_var`, then clear `topic_source_var` so the
    /// fresh `$_` binding shadows an enclosing `given`'s topic without writing
    /// back to its source variable. Paired with `ExitPointyTopic`.
    EnterPointyTopic,
    /// Leave a pointy-topic scope opened by [`Self::EnterPointyTopic`]:
    /// restore the saved `$_` and `topic_source_var`. Stack: `[] → []`.
    ///
    /// Emitted after the branch body of an `if COND -> $_ { }` /
    /// `with COND -> $_ { }` (and their `elsif`/`orwith` chains), so the
    /// branch's topic binding does not survive the statement.
    ExitPointyTopic,
    /// Read an `@`-sigiled variable by name. Stack: `[] → [array]`.
    ///
    /// The operand is the constant-pool index of the name *with* its `@`
    /// sigil (possibly package-qualified: `@Foo::list`). Emitted for an
    /// `@name` read that has no local slot (a `my @a` read through a slot
    /// compiles to [`Self::GetLocal`] instead): `our`/package arrays, dynamic
    /// `@*ARGS`, arrays captured by name from an enclosing scope, and the
    /// read-back after an `@`-declaration in expression position.
    ///
    /// The lookup tries `@!attr` / `@.attr` attribute storage on `self`
    /// (`X::Syntax::NoSelf` when there is no `self`), atomic and
    /// thread-shared arrays, `env`, the running module's file-scope lexicals,
    /// enclosing packages' class-body lexicals, and persisted package-block
    /// statics. An unknown `@*x` reads as `Nil` (so `@*x // default` falls
    /// through), and any other undeclared name as a fresh empty Array.
    GetArrayVar(u32),
    /// Read a `%`-sigiled variable by name. Stack: `[] → [hash]`.
    ///
    /// The `%` twin of [`Self::GetArrayVar`]: the operand names the variable
    /// with its `%` sigil, the lookup chain is the same (`%!attr`/`%.attr`,
    /// `env`, module and class-body lexicals, package statics), and an
    /// undeclared plain name reads as an empty Hash. Emitted for a slotless
    /// `%name` read such as `%*ENV`, `%Foo::h` or an `our %h`.
    GetHashVar(u32),
    /// Resolve a bare identifier used as a term. Stack: `[] → [value]`.
    ///
    /// The operand is the constant-pool index of the identifier as written
    /// (`Int`, `Foo::Bar`, `pi`, `Int:D`, `Array[Str]`). Emitted for a
    /// sigilless name that is not a slot-resolved sigilless binding, a
    /// constant or a call with arguments. The resolver, in order: dispatches
    /// a no-paren `nqp::op` term, rejects a package-qualified name the current
    /// compunit cannot see (#7797), invokes an imported nullary routine that
    /// shares its name with a type, substitutes bound generic type
    /// parameters (`T:D` → `Int:D`, `Box[Type]` → `Box[Int]`), prefers a
    /// nested class's qualified name inside its parent, then tries the term
    /// constants (`i`, `NaN`, `Inf`, `Empty`), pseudo-package names (`MY`,
    /// `CALLER`, ...), enum values, `env`, types, `our` constants and
    /// file-scope module constants. Registers `REPL`/`Perl6::Compiler` on
    /// first use. The short name of a type private to some class body raises
    /// `X::Undeclared::Symbols`; any other name nothing claims degrades to
    /// the name itself as a `Str` (the old bareword-string fallback).
    GetBareWord(u32, ByNameReason),
    /// Read a type capture in scope by its bare name: `T` inside a routine
    /// with a `::T` parameter, or inside a method of `role R[::T]`. Stack:
    /// `[] → [type]`.
    ///
    /// The capture is a lexical of the routine (rakudo binds `::T` as one),
    /// so the binding the binder or the role composition made is the answer,
    /// read from `env` under the name while its `TypeCaptureBound` marker is
    /// set. With no such binding live (a role method run on the bare role
    /// type object) it resolves as [`Self::GetBareWord`] does.
    GetTypeCapture(u32),
    /// Whether the scalar named by the constant retains a container:
    /// `true` for a writable scalar or read-only parameter, `false` for a
    /// value-bound name. Stack: `[] → [Bool]`.
    ///
    /// The `//=` / `||=` / `&&=` short-circuit desugar branches on it to return
    /// the LHS container or its bare value when it keeps the current value
    /// (`Interpreter::var_has_container`).
    VarHasContainer(u32),
    /// [`Self::GetBareWord`] for a bare word that spells a `$`-scalar of the
    /// SAME scope (`my $bar = 3; say bar`). Stack: `[] → [value]`.
    ///
    /// `$bar` and the term `bar` are different symbols in Raku, but mutsu keeps
    /// the scalar sigil-stripped under the bare key `bar` in `env`, where a
    /// sigilless binding (`my \bar`, `-> \bar`) lives too. The compiler knows
    /// which of the two the local is, so it says so here: the resolver is the
    /// `GetBareWord` one with the `env[name]` read left out — that entry is the
    /// scalar, not a term — and a name nothing else claims is an undeclared
    /// routine (`X::Undeclared::Symbols`, rakudo's "Undeclared routine") rather
    /// than the bareword-string fallback.
    GetBareWordOverScalar(u32, ByNameReason),
    /// Push a CORE term keyword's value (`True`, `False`, `Nil`, `Empty`,
    /// `Any`), preferring a binding of the same name that a module's run-time
    /// `sub EXPORT` hook installed into the importing scope (#9047).
    ///
    /// Emitted ONLY for a compunit that `use`d such a module — everywhere else
    /// these keywords stay folded to a plain `LoadConst` — so the env probe is
    /// never on the path of an ordinary `True`. `name_idx` is the keyword's
    /// name in the constant pool and `fallback_idx` the folded constant to use
    /// when nothing shadows it, which is also the answer whenever the hook
    /// installed some other set of names.
    GetShadowableTerm { name_idx: u32, fallback_idx: u32 },
    /// The run-time half of `Expr::ExportTermOrCall` (#9339): when a
    /// `sub EXPORT` hook installed a sigilless term under the constant-pool
    /// name `name_idx`, push it and jump to `end`, skipping the zero-arg call
    /// compiled right after this op; otherwise fall through into that call.
    GetExportTermOrJump { name_idx: u32, end: u32 },
    /// Materialize a pseudo-package or package stash as a hash. Stack:
    /// `[] → [stash]`.
    ///
    /// The operand is the constant-pool index of the stash's name, including
    /// its trailing `::` (`CALLER::`, `OUTER::`, `GLOBAL::`, `Foo::`).
    /// Emitted for a bare pseudo-package or package term (`OUTER::`,
    /// `CALLER::CALLER::`, `Foo::`) that [`Self::GetLexicalStash`] could not
    /// compile to a fixed lexical scope description.
    ///
    /// `CALLER::` chains snapshot the caller frame at the requested depth and
    /// stamp the stash with its origin package, routine and unit (so a
    /// `.WHO`/lookup through it resolves there); `OUTER::` exposes every
    /// visible `env` entry under its sigiled name; a package name builds the
    /// package's symbol table. The stash is a fresh map on every execution.
    GetPseudoStash(u32),
    /// `Name::<key>` / `Name::{$key}`: [`Self::GetPseudoStash`] fused with its
    /// one-key hash subscript. Pops the key. An ordinary package's stash is
    /// read for that key alone instead of being built whole (#9171); every
    /// other stash is built as `GetPseudoStash` builds it. The read itself is
    /// the ordinary `Index`.
    GetPseudoStashKeyed(u32),
    /// Build a lexical pseudo-stash from a compiler-baked scope description.
    /// Unlike `GetPseudoStash`, this names exactly one lexical frame, so an
    /// inner `MY::` cannot accidentally expose captured outer variables.
    /// `routines` says which routines the pad holds besides those entries.
    GetLexicalStash {
        spec_idx: u32,
        routines: LexicalStashRoutines,
    },
    /// Replace the role *group* type object on the stack with the INDIVIDUAL
    /// parametric role that was just declared (the group's current candidate).
    /// Emitted right after a `role` declaration used in expression position, so
    /// `(role R { ... })` evaluates to a `ParametricRoleHOW`-backed role like it
    /// does in Rakudo, while the installed name `R` keeps resolving to the
    /// `ParametricRoleGroupHOW` group.
    RoleGroupToCandidate,
    /// Push the type object of the class most recently registered by
    /// `RegisterClass` in THIS bytecode stream (no intervening opcode may run
    /// between the two). Emitted right after a NAMED `class` declaration used
    /// in expression position (`(class A { ... })`), so the expression
    /// evaluates to the type object the declaration just created — never a
    /// name-based lookup of the bareword `A`, which can resolve to an
    /// unrelated, same-named class from a completely different scope (e.g. a
    /// class re-declared inside `EVAL`'d code that runs in a different
    /// package than the caller — see
    /// `news/2026-08/class-decl-expr-is-not-a-name-lookup.md`).
    PushLastRegisteredClass,
    /// Push the role group type object most recently installed by
    /// `RegisterRole`. Emitted immediately after a named role declaration in
    /// expression position so lookup uses the declaration's actual qualified
    /// registry key rather than its potentially shadowed bare source name.
    PushLastRegisteredRole,

    // -- Arithmetic --
    /// Infix `+`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// Fast paths first: `Int + Int` that does not overflow, `Num + Num` and
    /// two big integers are computed inline, unless a user `infix:<+>` is in
    /// scope (a user candidate may override even native addition). Everything
    /// else goes through the generic Junction threading
    /// (`eval_binary_with_junctions`), then a user `infix:<+>` candidate,
    /// `Range` arithmetic, temporal (`Instant`/`Duration`/`Date`) operands, and
    /// finally the numeric coercion of both operands into
    /// `crate::builtins::arith_add` (`src/builtins/arith/add_sub.rs`), the
    /// one implementation every `+` form shares (ADR-0118).
    Add,
    /// Infix `-`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// The twin of [`Self::Add`]: the same fast paths, the same user
    /// `infix:<->` override check, Junction threading, `Range` and temporal
    /// operand handling, and `crate::builtins::arith_sub` for the rest.
    Sub,
    /// Infix `*`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// Same structure as [`Self::Add`] (inline `Int`/`Num`/big-integer fast
    /// paths unless a user `infix:<*>` exists, then Junction threading and a
    /// user candidate), ending in `crate::builtins::arith_mul`
    /// (`src/builtins/arith/mul_div_mod.rs`).
    Mul,
    /// Add, subtract, or multiply operands that the compiler knows are native
    /// integers. `unsigned` selects the machine `u64` operation; the native
    /// declaration's narrower width is enforced when the value is stored.
    NativeIntArithmetic { op: CompoundBaseOp, unsigned: bool },
    /// Infix `/`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// No inline fast path: both operands go through Junction threading and
    /// a user `infix:</>` candidate, then `crate::builtins::arith_div`
    /// (`src/builtins/arith/mul_div_mod.rs`). Two integers give a `Rat`;
    /// `1/0` is a zero-denominator `Rat`, which only throws
    /// `X::Numeric::DivideByZero` once it is used as a number.
    Div,
    /// Infix `%` (modulo). Stack: `[left, right] → [result]` (right on top).
    ///
    /// Junction threading and a user `infix:<%>` candidate, then
    /// `crate::builtins::arith_mod` (`src/builtins/arith/mul_div_mod.rs`), the
    /// same routine [`Self::IntMod`] and [`Self::DivisibleBy`] use: floored
    /// for integers, exact for rationals. Temporal operands are handled
    /// before the numeric coercion.
    Mod,
    /// Infix `**`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// Skips its fast path when a user `infix:<**>` is in scope, then
    /// Junction threading, a user candidate, and `crate::builtins::arith_pow`
    /// (`src/builtins/arith/pow_negate.rs`). `Int ** Int` stays an `Int`
    /// (big when needed) for a non-negative exponent.
    Pow,
    /// Prefix `-` (numeric negation). Stack: `[v] → [-v]`.
    ///
    /// A `Str` operand is numified first (`X::Str::Numeric` when it is not
    /// a number; an empty string negates to `0`). A type object warns and
    /// resumes with its negated numeric zero (`-Int` is `0`, `-Num` is
    /// `-0e0`), except `Mu`, which has no candidate, and a class with a user
    /// `Numeric` method, which is called first. The result comes from
    /// `crate::builtins::arith_negate` (`src/builtins/arith/pow_negate.rs`).
    /// A Junction operand is not threaded here.
    Negate,
    /// Prefix `+^` (integer bitwise negation, two's complement). Stack:
    /// `[v] → [+^v]`. The operand is numified, then negated by
    /// `crate::builtins::int_bitneg`.
    IntBitNeg,
    /// Prefix `?^` (boolean bitwise negation). Stack: `[v] → [Bool]`: the
    /// opposite of the operand's truthiness.
    BoolBitNeg,
    /// Prefix `~^` (string bitwise negation). Stack: `[v] → [result]`.
    ///
    /// A `Buf`/`Blob`/`utf8` operand has each byte inverted and keeps its
    /// type. Anything else is
    /// stringified and its UTF-8 bytes are inverted, decoded lossily back
    /// into a `Str`.
    StrBitNeg,
    /// Prefix `|` (slip). Stack: `[v] → [Slip]`.
    ///
    /// The operand is decontainerized first, so `|$x` flattens an itemized
    /// list. A deferred `Seq` is pulled (and consumed), a `gather` is forced
    /// with its side effects (a `lazy gather` stays lazy), and a list,
    /// array, range or hash is turned into a `Slip` of its elements. Emitted
    /// for prefix `|EXPR` and for the `name |capture` listop form.
    MakeSlip,
    /// `|x` as the argument of a routine that ignores named arguments
    /// (`[+] |%h`), before its `MakeSlip`: a hash or a pair, which is nothing
    /// but named arguments, becomes an empty `Slip`, a capture or a match its
    /// positionals; any other value stays.
    /// Stack: `[v] → [v']`.
    SlipPositionals,
    /// `MakeSlip` on the value `depth` entries below the stack top, in place:
    /// a `|EXPR` argument flattened once the arguments after it are on the
    /// stack, as rakudo builds the capture (#19135).
    MakeSlipAt(u32),
    /// `MakeSlipAt` for a `|EXPR` that is no argument (`[|$p]`, `my @a = |%h`,
    /// a block's value): a pair, or an entry of an object hash, is an item
    /// that keeps its key, where an argument list names an argument by the
    /// key's string (#23588).
    MakeListSlip(u32),
    /// Replace the value `depth` entries below the stack top, when it is an
    /// Array, with a List of its elements' own containers; any other value
    /// stays. Emitted before the `MakeSlip`/`MakeSlipAt` of a `|@a` whose
    /// elements stay reachable (`for |@a { $_++ }`, `(|@a, 5)`): rakudo slips
    /// the containers (#23155).
    ArrayElementCells(u32),
    /// `MakeSlip` for a `|EXPR` in a capture literal (`\(|@a)`, `\(|%h)`): an
    /// Array slips its elements' containers, and a Hash named arguments that
    /// are its entries' containers (#23611).
    CaptureSlipCells,
    /// Before the `MakeSlip`/`MakeSlipAt` of a `|EXPR` argument: when the
    /// callee binds some positional parameter to the caller's container
    /// (`is rw`, `is raw`, `\x`, `|c`), an Array operand becomes the List of
    /// its elements' own containers, as rakudo always slips them. Every other
    /// callee gets the values, which it cannot tell apart (#23190).
    SlipArgCells(Box<SlipArgMark>),
    /// Demote a top-level `Slip` VALUE to a `Seq`, so a `**@`-slurpy
    /// consumer (`say`, `put`, `print`, `note`) does not flatten it. Stack:
    /// `[v] → [v']`; anything that is not a `Slip` passes through.
    ///
    /// Emitted for each argument of those I/O routines that is not written
    /// as `|EXPR`: a `.Slip`/`slip(...)` value is data and stays one
    /// argument (gisting as `(...)`), while a `|EXPR` pipe-slip skips this
    /// op and still flattens. See `exec_say_op` / `flatten_slip_args`.
    DeSlip,
    /// Check a value against a pointy block's sub-signature before the reads
    /// that take it apart. Stack: `[v, signature] → [Nil]`; `min` and `max`
    /// are the positional counts of `mutsu_syntax::unpack_check`.
    UnpackCheck { min: i32, max: i32 },
    /// `[v] → [cell]`: a block's plain (read-only) scalar parameter returned
    /// as the block's value is that parameter's own read-only `Scalar`, a
    /// fresh one per call (#17134): `-> $k { $k }($a).VAR.^name` is `Scalar`,
    /// two calls hand back distinct containers, and an assignment through the
    /// result is "Cannot assign to a readonly variable or a value". A value
    /// with no item semantics behind a cell (a list, a `Seq`) and a container
    /// pass through unchanged.
    ReadonlyParamCell,
    /// `GetLocal(slot)` followed by [`OpCode::ReadonlyParamCell`], fused: a
    /// plain parameter in local `slot` returned bare. One dispatch instead of
    /// two on every base case of a recursive routine that returns its
    /// parameter (#20099).
    ReadonlyParamLocal(u32),
    /// [`OpCode::ReadonlyParamCell`] for a parameter whose nominal type (the
    /// constant at the index) is a user type: only the type registry knows
    /// whether it itemizes (a subset of `Any`, a class doing `Iterable`), so
    /// a type that does not leaves the value bare (#20065).
    ReadonlyParamCellTyped(u32),
    /// Read a `ContainerRef` on the stack top through its cell, pushing the
    /// plain value it holds (a no-op for everything else). Emitted where a
    /// compiler-synthesized temp must hold a *value snapshot* rather than an
    /// alias — the `++`/`--` lowerings on an rw-accessor lvalue, whose temp
    /// global would otherwise be bound to the accessor's own container and, on
    /// the next iteration of a loop, be written *through* by `SetGlobal`,
    /// storing the cell into itself.
    DerefContainer,
    /// Strip ONE level of `Scalar` itemization. Stack: `[v] → [v']`; a value
    /// that is not a `Scalar` wrapper passes through.
    ///
    /// Deliberately shallow: it is not the recursive `Value::descalarize` and
    /// does not touch an Array's itemized `ArrayKind` flag (see the decont
    /// family note in `value/mod.rs` §3). Emitted after a call argument that
    /// needs its container stripped for slurpy flattening, and for a bind
    /// target that returns an aggregate.
    Decont,
    /// Snapshot a list's elements to plain VALUES: pop a list/array and push a
    /// fresh real array where every element is read through its `ContainerRef`
    /// cell (`:=` / list-element container alias) and descalarized. Used by
    /// list assignment (`($a, $b) = ($b, $a)`) to buffer the RHS value list
    /// BEFORE writing any LHS container, so a write cannot corrupt a later read
    /// of an aliased element. Bounded (only the elements already reified are
    /// touched), so it stays lazy-safe when applied to a finite prefix slice.
    DecontListElems,
    /// Itemize (containerize) an Array/List value so it behaves as a single
    /// item in list context. Emitted when `$` variable values are used inside
    /// `ArrayLiteral` or assigned to `@`/`%` targets.
    Itemize,
    /// [`OpCode::Itemize`] for a `$.attr` call argument: the accessor's own
    /// container, handed out when the parameter binds one, stays as it is.
    ItemizeArg,
    /// After the `.item` call of an argument (`f($(5))`, `f($x.item)`): when
    /// the parameter it goes to binds a container (the verdict of the
    /// [`Self::MarkRwArgRefContext`] in front of the call), replace the item
    /// on the stack by its container. That is the variable's, named by the
    /// constant and the local slot (`u32::MAX` for a free name) of the
    /// payload, or a fresh one for a value.
    ItemArgContainer(Option<(u32, u32)>),
    /// De-itemize a `for … -> @a` chunk element while preserving the source
    /// array's element type (see `Expr::DeitemizeForBind`). Falls back to plain
    /// list flattening for non-array values.
    DeitemizeForBind,
    /// Pop the bound value's source-variable names and the bound value and
    /// push the bind marker an indexed `:=` hands the index-assign ops (see
    /// `Interpreter::unwrap_bind_index_value`).
    IndexBindValue,
    /// Strip ONE level of itemization for a zen slice (`$a[]` / `$a<>`):
    /// an itemized Array/List drops its Scalar container (kind flag) so a
    /// following list context flattens it; a `Scalar` wrapper unwraps.
    /// Everything else passes through unchanged.
    DeitemizeZen,
    /// Like `Itemize`, but skips itemization when the named scalar variable is
    /// bound (`:=`) to a Positional value. A bound scalar is NOT a Scalar
    /// container, so `@a = $bound` must flatten (matching Raku). The argument is
    /// `name_idx` is the constant-pool index of the variable name; `slot` is
    /// its compiler-resolved local, when one exists. Emitted for `@a = $var`.
    ItemizeVar { name_idx: u32, slot: Option<u32> },
    /// Wrap the top-of-stack value in a Scalar container.
    /// Used for `my $ = expr` (anonymous scalar) in argument position,
    /// so the anonymous container is preserved in immutable List contexts.
    WrapScalar,
    /// Wrap the top-of-stack value in a typed `ContainerRef` cell and register
    /// its `of`-type constraint (the u32 is the constant-pool index of the type
    /// name). Emitted for a typed anonymous scalar `my T $` used as a value, so
    /// the constraint travels with the value (e.g. into a `Pair` value) and
    /// `.value = ...` can raise X::TypeCheck::Assignment.
    WrapTypedContainer(u32),
    /// Recursively flatten a list value into a real Array (like *@ slurpy).
    /// Used to populate @_ in bare if blocks.
    FlattenSlurpy,

    // -- Logic / coercion --
    /// Prefix `!` / `not`. Stack: `[v] → [Bool]`: the negated truthiness.
    ///
    /// Truthiness is Raku's `.Bool`, so a user `Bool` method is called. A
    /// `Failure` operand is marked handled (testing it defuses it). Also
    /// emitted to negate an `until` loop condition.
    Not,
    /// The negation of a precomposed negated set glyph (`∉`, `⊄`, ...).
    /// Stack: `[v] → [Bool]`, or `[Junction] → [Junction]`. Rakudo declares those
    /// glyphs over `Any`, so a Junction operand autothreads and the negation
    /// applies to each eigenstate of the positive operator's answer, keeping the
    /// junction's kind. Anything else is [`Self::Not`].
    NotThreaded,
    /// Prefix `?` / `so`. Stack: `[v] → [Bool]`: the operand's truthiness.
    ///
    /// A bare regex (a `Regex` value, or a regex routine) is matched against
    /// the current topic `$_` instead of being tested for definedness, as
    /// Raku's `Regex.Bool` does. A `Failure` operand is marked handled. A
    /// not-yet-run `.map`/`.grep` Seq is forced to see whether it is empty.
    BoolCoerce,
    /// Tag the top-of-stack value with the variable name it was read from
    /// (`name_idx` constant), for `is rw`/`is raw`/`:=` aliasing and
    /// list-element container capture. `slot` is the emitting frame's local
    /// slot for that name at this site (shadow-slot-exact), or `u32::MAX`
    /// when the source is not a local of this frame.
    WrapVarRef { name_idx: u32, slot: u32 },
    /// Resolve a `WrapVarRef`-tagged top-of-stack value to the *shared cell* of
    /// the variable it names, boxing the variable's local slot into a
    /// `ContainerRef` if it is not one already (`capture_var_cell_inner` with
    /// `box_type_objects`, i.e. exactly what `MakeArray` does per List element).
    ///
    /// Emitted for a `return-rw` operand that names a plain scalar lexical
    /// (ADR-0059 Slice 2): `sub f() { return-rw $v }` must hand the caller `$v`'s
    /// container, so a later `my $r := f(); $r = 5` — or an element write through
    /// a returned list of containers — writes `$v` itself. `MakeArray`/
    /// `MakeCapture`/`MakePair` consume the `VarRef` tag inline; this opcode is
    /// the standalone spelling for the one-value case.
    CaptureVarCell,
    /// Resolve a `WrapVarRef`-tagged top-of-stack `$`-scalar to the shared cell
    /// an `is rw` parameter binds (`capture_rw_arg_cell`): like
    /// [`Self::CaptureVarCell`], but a slot holding a Hash/Array/object is
    /// boxed too, since a `$` variable is a Scalar whatever it holds. Emitted
    /// for each `$`-variable element of the argument list the parser relays to
    /// `__mutsu_assign_named_sub_lvalue`
    /// (`f($h) = 1`), where `MakeArray` would otherwise hand the routine the
    /// bare aggregate and an `is rw` parameter would reject it (#11077). A
    /// value that is not a `VarRef` passes through untouched.
    CaptureRwArgCell,
    /// The `return-rw` / `is rw` tail operand on top of the stack is a
    /// READONLY `$` parameter (`sub w($p) is rw { $p }`): it hands back a
    /// value, not a container. When that value is a Hash/Array, record it in
    /// `Interpreter::readonly_rw_tail` so assigning to the call refuses
    /// instead of storing into the caller's aggregate (#11108). The stack is
    /// left untouched.
    MarkReadonlyRwTail,
    /// ADR-0067: the `is rw` tail of a method whose body is a bare private
    /// attribute (`method acc is rw { $!v }`) hands its caller the
    /// *attribute's* container, not a copy of its value.
    ///
    /// The other rw-tail shapes already do: a sigil-less `\x` parameter tail is
    /// boxed by [`Self::CaptureVarCell`] (slice 1), and an `@!a[$i]` /
    /// `%!h{$k}` tail is promoted by the subscript's own container-mode compile.
    /// The bare `$!v` tail was the one shape left out, because the method frame
    /// stores the attribute in a *seeded local slot* — boxing that slot would
    /// mint a cell disconnected from the instance. So this op reaches past the
    /// slot to `self`'s own attribute cell and promotes it, exactly as
    /// [`Self::MarkAccessorRefContext`]'s consumer does for a public accessor,
    /// which is what makes the two agree by construction.
    ///
    /// The operand is the constant-pool index of the *bare* attribute name
    /// (`v` for `$!v`); the instance stores it under that name for a public
    /// `has $.v` and under `v!` for a private-only `has $!v`. Replaces the
    /// top-of-stack plain read, and leaves it untouched when there is no
    /// instance invocant or the slot is aggregate-shaped (an `@`/`%` value is
    /// already a shared container and has its own accessor path).
    AttrContainerRef(u32),
    /// `my $p := $.w`: replaces the top-of-stack accessor read with `self`'s
    /// attribute cell only when `w` is a public `is rw` attribute (the cell
    /// `self.w` would hand back), and leaves the value untouched otherwise, so
    /// binding a plain public attribute keeps a copy (#14689). Operand: the
    /// constant-pool index of the bare attribute name.
    // Cost: O(a + m), a = the class's attributes, m = its MRO length.
    PublicRwAttrContainerRef(u32),
    /// `do { $o.w = 4 }` as the source of a bind: pops the invocant `$o`, and
    /// replaces the assigned value below it with the attribute's cell when `w`
    /// is a generated `is rw` accessor. The method is not called again, so the
    /// value stays for a method the class wrote. Operand: the constant-pool
    /// index of the accessor's name.
    // Cost: O(a + m), a = the class's attributes, m = its MRO length.
    AssignedAccessorContainer(u32),
    /// Follows the plain [`Self::GetLocal`] read of a `$!attr`/`$.attr`
    /// positional call argument, honoring a pending [`Self::MarkRwArgRefContext`]
    /// / [`Self::MarkRwArgRefContextCallee`] the same way [`Self::AttrContainerRef`]
    /// honors [`Self::MarkAccessorRefContext`] — the marker producer sits
    /// between the two ops, exactly as it sits between `$c`'s own
    /// [`Self::GetLocal`] and the `.v` [`Self::CallMethodMut`] that resolves
    /// an accessor-shaped argument, so the callee-side gate's stack-depth
    /// arithmetic (calibrated for that one already-pushed intermediate value)
    /// does not need a second convention.
    ///
    /// `$!attr` reads through a *seeded local slot* (see [`Self::AttrContainerRef`]'s
    /// doc comment), so an ordinary attribute-typed positional argument
    /// (`g.take($!buffer)`) compiled to a bare [`Self::GetLocal`] carried no
    /// hook for an `is rw`/`is raw` callee parameter to alias the caller's
    /// attribute cell through — the writeback machinery had nowhere to attach,
    /// so the mutation was either silently lost, or (worse) misapplied to the
    /// CALLEE's own same-named attribute if one happened to exist (#8904).
    ///
    /// Consumes (and unconditionally clears) the `ACCESSOR_REF` mark bit: when set,
    /// pops the plain value [`Self::GetLocal`] just pushed and replaces it
    /// with `self`'s attribute promoted to its shared `ContainerRef` cell, so
    /// the argument aliases the SAME cell every other read/write of that
    /// attribute observes — the caller's actual storage, not a value
    /// snapshot. When the flag is unset (the overwhelming common case — most
    /// calls never touch an `is rw` parameter) or the promotion declines, this
    /// is a no-op and the plain value is left in place.
    ///
    /// The operand is the constant-pool index of the *bare* attribute name
    /// (same encoding as [`Self::AttrContainerRef`]'s operand).
    ResolveAttrRwCandidate(u32),
    /// Signal that the next SetLocal is a `:=` bind (preserve container type for `@` vars).
    MarkBindContext,
    /// Signal that the next SetLocal binds a `$` scalar to a Positional value via
    /// `:=`, so it must be recorded as decontainerized (so `@a = $bound` flattens).
    MarkScalarBindContext,
    /// Marks the next SetLocal/SetGlobal as a raw (non-itemizing) bind of a
    /// sigilless target (`-> \v` loop-param binds). Skips scalar-store
    /// itemization ONLY — no readonly/decont/bind side effects.
    MarkParamRawBindContext,
    /// Signal that the next SetLocal is a `:=` rebind (not a VarDecl).
    /// Triggers cleanup of old bind pairs and reverse aliases.
    MarkRebindContext,
    /// Emitted immediately before a `CallMethod`/`CallMethodMut` whose result is
    /// wanted as a *container* rather than a value copy (a `:=` bind RHS like
    /// `my $ref := $obj.attr`, or the inner call of a `.VAR` chain like
    /// `$obj.attr.VAR`). When the call resolves to a public attribute accessor
    /// read, the attribute slot is promoted to a shared `ContainerRef` cell and
    /// the cell itself is returned, giving the caller the attribute's container
    /// identity. Consumed (and unconditionally cleared) at CallMethod entry, so
    /// it cannot leak past the one dispatch it was emitted for.
    MarkAccessorRefContext,
    /// Emitted immediately before the `CallMethod` of a `.values` call whose
    /// result only a loop reads, one that cannot tell an element's container
    /// from its value (`for %h.values { $sum += $_ }`). A plain Hash on top
    /// of the stack then answers with its values, instead of promoting every
    /// element to a shared cell (#22888). Any other receiver is left alone.
    MarkValuesReadContext,
    /// Emitted immediately before the `CallMethod`/`CallMethodMut` of an
    /// explicit zero-argument `.list` call (not the `@$s` contextualizer, which
    /// reaches the VM as the same method name). When the invocant on top of the
    /// stack is a `Seq` whose body is already reified and not yet taken, it is
    /// consumed: the body is marked taken and replaced by a fresh `Seq` over its
    /// elements, so `$s.list; $s.List` throws `X::Seq::Consumed` as in raku
    /// (#9930). Any other invocant is left untouched; a still-deferred source is
    /// consumed by the method dispatch itself.
    ConsumeReifiedSeq,
    /// ADR-0067, the E6 producer: [`Self::MarkAccessorRefContext`] emitted
    /// before the *invocant* of an lvalue method call (`$c.v.snitch = 9`), and
    /// honoured only when the program could actually have a raw-invocant
    /// callee.
    ///
    /// The compiler cannot decide that: rawness depends on the invocant's
    /// runtime type and, for the dynamic spellings, on a runtime method-name
    /// string, so the marker is emitted for every `$obj.acc.m = v`. But the
    /// container it asks for is *only* consumed when the callee binds parameter
    /// zero raw, and slice 3a already maintains exactly that question as its VM
    /// gate's pre-filter — a set-only registration flag
    /// (`Registry::any_raw_invocant_method`, read through slice 3b's lock-free
    /// mirror `any_raw_invocant_method_possible`) or/ed with the native
    /// raw-invocant table, keyed by the method's name. This op asks the same
    /// pair before setting the flag (see the operand below), so an lvalue
    /// invocant whose callee cannot be raw pays one predicate instead of an
    /// attribute-slot promotion plus an MRO walk per iteration. Measured: on a
    /// tight `$o.i.w = $n` loop the ungated marker cost ~14%; gated it is
    /// within noise of not emitting it at all.
    ///
    /// Sharing `MarkAccessorRefContext`'s flag rather than adding a second one
    /// is deliberate — the *consumer* (`try_fast_accessor_read`'s `want_ref`
    /// branch) must stay one code path, or the container the `:=` bind gets and
    /// the container the lvalue invocant gets could drift apart.
    ///
    /// The operand is the constant-pool index of the *outer* method's name — the
    /// one whose invocant this is — or `None` for the dynamic spelling
    /// (`$o.v."$name"() = v`), where the name is only a runtime string. With the
    /// name in hand the gate is character-for-character slice 3a's own filter
    /// (`any_raw_invocant_method || native_method_returns_raw_invocant(name)`),
    /// evaluated one op earlier; without it the gate must pass, which is the
    /// conservative direction. This is what keeps `$o.i.w = $n` free even under
    /// 6.e, where the native `snitch` row exists and a name-blind gate would let
    /// every lvalue invocant through.
    MarkLvalueInvocantRefContext(Option<u32>),
    /// ADR-0067, the argument producer: [`Self::MarkAccessorRefContext`]
    /// emitted before a positional *argument* that is an attribute-accessor
    /// read (`g($c.v)`), and honoured only when the named callee can actually
    /// bind that position to the caller's container.
    ///
    /// An `is rw` / `is raw` / sigil-less parameter binds a location, and the
    /// binder already accepts a bare `ContainerRef` argument as one. What was
    /// missing is a *producer*: an accessor read compiles to a value copy
    /// everywhere except a `:=` bind RHS and (since the E6 producer) an lvalue
    /// invocant, so `sub g($y is rw) {...}; g($c.v)` died with "expects a
    /// writable container" and its `is raw` twin silently dropped the write.
    ///
    /// Emitting the plain marker for every argument would make each
    /// `f($obj.attr)` pay an attribute-slot promotion plus an MRO walk to mint
    /// a container that nothing consumes — the cost E6 measured at ~14% for the
    /// lvalue-invocant spelling. So the marker carries the callee's name and
    /// the argument's positional index, and the VM asks whether any registered
    /// candidate of that name declares a container-binding parameter there.
    /// The compiler cannot answer that itself: a routine may be declared after
    /// its use site (the reason `__mutsu_assign_named_sub_lvalue` resolves at
    /// run time too).
    ///
    /// Over-approximating is the safe direction — the *consumer*
    /// (`try_fast_accessor_read`'s `want_ref` branch) hands back a container
    /// only for a zero-argument read of a public `is rw` scalar attribute
    /// accessor and ignores the flag otherwise — so a multi with any
    /// container-binding candidate at that position passes the gate.
    MarkRwArgRefContext { callee_idx: u32, positional: u32 },
    /// ADR-0067, the argument producer for a callee that has **no
    /// compile-time name**: a method call, whose invocant's class is only known
    /// at run time (`$s.take($c.v)`), and a call through a code value
    /// (`my $r = &g; $r($c.v)`).
    ///
    /// [`Self::MarkRwArgRefContext`] gates on the callee's *name*, so neither
    /// of these spellings could use it. They do not need a name: measured with
    /// `--dump-bytecode`, every one of them pushes the callee — the method's
    /// invocant, or the code object itself — **before** its arguments, so at
    /// the instant this op runs the real callee is already on the stack, one
    /// slot below the argument being compiled for each earlier positional
    /// (`RwArgCalleeMark::positional + 1`). The gate therefore asks the actual
    /// callee rather than over-approximating over every routine that shares a
    /// name.
    ///
    /// Sets the same `ACCESSOR_REF` mark bit as the other four producers,
    /// deliberately: the consumer (`try_fast_accessor_read`'s `want_ref`
    /// branch) must stay one code path, or the container a `:=` bind gets and
    /// the container an argument gets could drift apart.
    MarkRwArgRefContextCallee(Box<RwArgCalleeMark>),
    /// Stands right before the call of an `EVAL` (or of a method that
    /// compiles in its caller's scope): the index into
    /// [`CompiledCode::eval_scopes`] of the names in scope at that call.
    EvalSite(u32),
    /// Slice 2a/2b (`docs/scalar-array-sharing.md`): signal that the next
    /// SetLocal/AssignExpr assigns to a `$` scalar via plain `=` and that the
    /// named source variable's container should be shared by reference. The
    /// operand is a constant-pool index for the source name (`@z`/`%h` for a
    /// whole-container RHS, or a scalar name for a chained `$r = $q`). The source
    /// is promoted to a shared `ContainerRef` cell so structural mutations
    /// (`.push`) through either name are seen by both. A no-op when the source
    /// does not hold a container (so a plain `$x = $y` stays a copy).
    MarkArrayShareSource(u32),

    // -- String --
    /// Infix `~` (string concatenation). Stack: `[left, right] → [result]` (right on top).
    ///
    /// Junction operands are threaded left-first (unlike the arithmetic
    /// ops). Each operand is stringified through `.Stringy` (falling back to
    /// `.Str`; a user method is called, a `Proxy` is FETCHed, a `Nil`
    /// operand warns and counts as `""`, an unhandled `Failure` throws), and
    /// the strings are joined by `crate::builtins::str_prim::concat`. An
    /// unshared left `Str` is grown in place. `infix_concat` is the one
    /// implementation shared with the `[~]` reduction.
    Concat,

    // -- Numeric comparison --
    /// Infix `==` (numeric equality). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Shares `num_eq_values` with `&infix:<==>` (the form `cmp-ok` calls),
    /// so both answer alike. Junction operands are threaded, a user
    /// `infix:<==>` candidate gets first refusal, a numeric type-object
    /// operand is an error, and two positional operands (arrays, lists,
    /// ranges, Seqs) compare their element *counts*. Everything else is
    /// compared after the numeric coercion bridge.
    NumEq,
    /// Infix `!=`. Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// `!==` spelled short: it evaluates `==` (threading Junctions through
    /// [`Self::NumEq`]'s body) and negates the collapsed result, so it always
    /// pushes a plain `Bool`. A user `infix:<!=>` candidate is tried first.
    /// See [`Self::NumNeNative`] for the native-integer form.
    NumNe,
    /// Native-int-aware `!=`.  Flags encode signedness of each operand:
    /// bit 0 = left is unsigned, bit 1 = right is unsigned.
    /// When cross-signed and the signed operand is negative, returns False
    /// (matching Rakudo's MoarVM behaviour for native int registers).
    NumNeNative(u8),
    /// Infix `<` (numeric). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Shares its body with the routine form (`&infix:<<>`), so both answer
    /// alike: Junction operands are threaded, a user `infix:<<>` candidate
    /// gets first refusal, an undefined operand warns and counts as `0`, and
    /// both operands go through the numeric coercion bridge (a list numifies
    /// to its element count).
    NumLt,
    /// Infix `<=` (numeric). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Shares its body with the routine form (`&infix:<<=>`), so both answer
    /// alike: Junction operands are threaded, a user `infix:<<=>` candidate
    /// gets first refusal, an undefined operand warns and counts as `0`, and
    /// both operands go through the numeric coercion bridge (a list numifies
    /// to its element count).
    NumLe,
    /// Infix `>` (numeric). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Shares its body with the routine form (`&infix:<>>`), so both answer
    /// alike: Junction operands are threaded, a user `infix:<>>` candidate
    /// gets first refusal, an undefined operand warns and counts as `0`, and
    /// both operands go through the numeric coercion bridge (a list numifies
    /// to its element count).
    NumGt,
    /// Infix `>=` (numeric). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Shares its body with the routine form (`&infix:<>=>`), so both answer
    /// alike: Junction operands are threaded, a user `infix:<>=>` candidate
    /// gets first refusal, an undefined operand warns and counts as `0`, and
    /// both operands go through the numeric coercion bridge (a list numifies
    /// to its element count).
    NumGe,
    /// Infix `=~=` / `≅` (approximately equal). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// The tolerance is `$*TOLERANCE` (default `1e-15`, relative). Two
    /// operands compare by relative difference, or by absolute difference
    /// when either is zero, and must be *strictly* within it
    /// (`$*TOLERANCE = 0` makes every comparison false). Shared with the
    /// hyper and meta forms (`»=~=«`) through `approx_eq_values`.
    ApproxEq,
    /// Container identity (`=:=`).
    /// The `u8` flags encode containerisation of operands:
    /// bit 0 = left operand is containerised,
    /// bit 1 = right operand is containerised.
    /// When an operand is containerised (came from a variable / index),
    /// non-reference values on the stack can never be the same container,
    /// so the operator returns False for non-Arc value types.
    /// Bit 3 compares one raw indexed operand (selected by bit 0 or 1) with
    /// the other value, using the element's runtime binding.
    ContainerEq(u8),
    /// Container identity (`=:=`) when both operands are named variables.
    /// The VM checks the alias table to see if the two variable names
    /// resolve to the same binding root.  Falls back to `values_identical`
    /// for reference types (Array, Hash, Sub, Instance, …).
    /// `left_slot`/`right_slot` are the local slots the names resolve to
    /// at the comparison (`NO_LOCAL_SLOT` when none): a name an inner scope
    /// shadows is that scope's slot, which a by-name lookup cannot tell.
    ContainerEqNamed {
        left_name_idx: u32,
        right_name_idx: u32,
        left_slot: u32,
        right_slot: u32,
    },
    /// Container identity (`=:=`) when one operand is a `.self` call and the
    /// other is a named variable.  `.self` hands back the invocant's *value*,
    /// never its container, so the two are the same container only when the
    /// named side has no container of its own either (a `:=` binding).
    /// `name_idx` names the *other* (non-`.self`) operand.
    ContainerEqDeconted { name_idx: u32 },
    /// Container identity (`=:=`) using raw container values.
    /// Compares HashEntryRef values by checking if they
    /// point to the same hash slot (Arc::ptr_eq + key equality).
    ContainerEqRaw,
    /// [`OpCode::ContainerEqRaw`] where one operand is an `@`/`%` variable:
    /// that variable is the Array/Hash itself, never a Scalar container, so
    /// the two are the same container only when they share a bound cell or
    /// slot (`@d[0] := @c`) — never because they hold the same value
    /// (`my @b := @a[0]; @a[0] =:= @b` is False).
    ContainerEqRawAggregate,

    // -- String comparison --
    /// Infix `eq` (string equality). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// All six string comparisons share `str_cmp_values`. Both operands are
    /// coerced through `.Stringy` (a user `Str` method is called, a `utf8`
    /// decodes, a `Proxy` is FETCHed), Junctions are threaded, and two Blobs
    /// compare bytewise. `eq` and `ne` answer in O(1) when the lengths
    /// differ.
    StrEq,
    /// Infix `ne`. Stack: `[left, right] → [Bool]` (right on top). `!eq`: it threads `eq` over Junctions and negates
    /// the collapsed result, so it always pushes a plain `Bool`. See
    /// [`Self::StrEq`] for the shared coercion.
    StrNe,
    /// `$local eq 'literal'` (or `ne` when `negate`), fused: compare a local
    /// slot's plain `Str` with a `Str` constant in place, without cloning
    /// either onto the stack (ADR-18357 D1). Stack: `[] → [Bool]`.
    ///
    /// Emitted only for a plain lexical and a literal operand outside every
    /// lexical-import scope. When the slot is not a plain `Str` read, or a
    /// user candidate of the operator is in scope, it runs exactly what
    /// `GetLocal(slot); LoadConst(const_idx); StrEq` would (ADR-18357 D3).
    StrEqLocalConst {
        slot: u32,
        const_idx: u32,
        negate: bool,
    },
    /// `$a OP $b` for two plain lexicals and one of the six string
    /// comparisons (`kind`: 0 `eq`, 1 `ne`, 2 `lt`, 3 `gt`, 4 `le`, 5 `ge`),
    /// fused: compare both slots' plain `Str`s in place, without cloning
    /// either onto the stack (ADR-18357 D1, as [`Self::StrEqLocalConst`]).
    /// Stack: `[] → [Bool]`. When a slot is not a plain `Str` read, or a user
    /// candidate of the operator is in scope, it runs exactly what
    /// `GetLocal(left); GetLocal(right); <the comparison>` would.
    StrCmpLocals { left: u32, right: u32, kind: u8 },
    /// Infix `lt` (string less than, by codepoint). Stack: `[left, right] → [Bool]` (right on top). See
    /// [`Self::StrEq`] for the shared coercion and Junction threading.
    StrLt,
    /// Infix `gt`. Stack: `[left, right] → [Bool]` (right on top). See [`Self::StrEq`].
    StrGt,
    /// Infix `le`. Stack: `[left, right] → [Bool]` (right on top). See [`Self::StrEq`].
    StrLe,
    /// Infix `ge`. Stack: `[left, right] → [Bool]` (right on top). See [`Self::StrEq`].
    StrGe,

    // -- Generic ordering (cmp-based) --
    /// Infix `before`: whether `left cmp right` is `Less`. Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Uses the generic `cmp` order (numbers numerically, Blobs bytewise,
    /// everything else as [`Self::Cmp`] would), through
    /// `before_after_values`.
    Before,
    /// Infix `after`: whether `left cmp right` is `More`. Stack: `[left, right] → [Bool]` (right on top). See
    /// [`Self::Before`].
    After,

    // -- Three-way comparison --
    /// Infix `<=>` (numeric three-way comparison). Stack: `[left, right] → [Order]` (right on top): an `Order` enum value (`Less`, `Same`, `More`), not an `Int`.
    ///
    /// Numeric, unlike [`Self::Cmp`]: a numeric type-object operand throws
    /// `X::Numeric::Uninitialized`, and both operands go through the
    /// numeric coercion bridge. A `NaN` on either side yields `Nil`
    /// (unordered). A `Complex` operand whose imaginary part is within
    /// `$*TOLERANCE` compares by its real part; otherwise it is an error.
    /// Junction operands are threaded.
    Spaceship,
    /// Infix `cmp` (generic three-way comparison). Stack: `[left, right] → [Order]` (right on top): an `Order` enum value (`Less`, `Same`, `More`), not an `Int`.
    ///
    /// A user `infix:<cmp>` candidate gets first refusal. The native
    /// candidate, shared with `&infix:<cmp>`, orders numbers numerically,
    /// strings by codepoint, and lists, pairs and ranges structurally, and
    /// compares an object through its user `Str`/`Stringy` method.
    Cmp,
    /// Infix `coll` (collation-aware three-way comparison). Stack: `[left, right] → [Order]` (right on top): an `Order` enum value (`Less`, `Same`, `More`), not an `Int`.
    ///
    /// Both operands are stringified and compared by the Unicode Collation
    /// Algorithm with the levels set by `$*COLLATION`
    /// (`crate::builtins::collation::coll_compare`).
    Coll,
    /// Infix `unicmp` (Unicode collation comparison). Stack: `[left, right] → [Order]` (right on top): an `Order` enum value (`Less`, `Same`, `More`), not an `Int`.
    ///
    /// As [`Self::Coll`], but always with the default collation settings:
    /// `$*COLLATION` is not consulted.
    Unicmp,
    /// Infix `leg` (string three-way comparison, "less, equal, greater").
    /// Stack: `[left, right] → [Order]` (right on top): an `Order` enum value (`Less`, `Same`, `More`), not an `Int`.
    ///
    /// Compares the operands' `.Stringy` by codepoint
    /// (`crate::builtins::str_prim::str_order`), with the same coercion and
    /// Junction threading as [`Self::StrEq`]. A Blob operand dies, as in
    /// Rakudo, which has no Blob candidate for `leg`.
    Leg,

    // -- Identity/value equality --
    /// Infix `===` (value identity). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// `$a.WHICH eq $b.WHICH`, so a class that overrides `WHICH` decides its
    /// own identity: value types compare by value, and containers and
    /// objects by identity. Shares `identical_values` with the routine form.
    StrictEq,
    /// Infix `!==`. Stack: `[left, right] → [Bool]` (right on top). Threads [`Self::StrictEq`] over Junctions and
    /// negates the collapsed result.
    StrictNe,
    /// Infix `eqv` (structural equivalence). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Same type and same structure, compared recursively by the pure
    /// `Value::eqv`. Before that comparison, `eqv_values` (shared with
    /// `&infix:<eqv>`) applies the lazy-iterable rules (two lazy operands
    /// throw instead of iterating forever), resolves `Proxy` elements,
    /// short-cuts the same Seq, and reifies and consumes a Seq operand (so a
    /// consumed Seq raises `X::Seq::Consumed`).
    Eqv,
    /// Smart match with compiled RHS expression at [ip+1..rhs_end).
    SmartMatchExpr {
        rhs_end: u32,
        negate: bool,
        /// LHS writeback target (boxed to keep `OpCode` at 48 bytes). `None`
        /// when the LHS is not a writable-through-name/-accessor expression.
        lhs: Option<Box<SmartMatchLhs>>,
        /// True when RHS was originally `m//` (MatchRegex), which affects
        /// failure return value: `m//` failure returns False, bare `//` returns Nil.
        rhs_is_match_regex: bool,
        /// True when the RHS is a plain `Regex` literal. Compile-time half
        /// of the Slice 6.3 step 2 gate that lets the smartmatch op skip its
        /// conservative post-match `env_dirty` re-sync (the runtime half checks
        /// `pending_local_updates` / `$/`-as-local). Excludes RegexWithAdverbs,
        /// named/Sub regex, substitution, transliteration, value smartmatch.
        rhs_pure_regex: bool,
        /// True when the RHS is written as a BARE `$_`. The RHS of a smartmatch
        /// normally runs with `$_` already bound to the LHS (`$x ~~ s///` has to
        /// topicalize `$x`), which would make `"ab" ~~ $_` evaluate `"ab" ~~
        /// "ab"` and lose the `Match` the topic's regex should have produced.
        /// Rakudo special-cases exactly this spelling — `("ab" ~~ ($_))` in
        /// parentheses really does answer `True` there — so the check is on the
        /// syntactic shape, not on whether the RHS happens to read the topic.
        rhs_is_bare_topic: bool,
    },

    // -- Divisibility --
    /// Infix `%%` (is divisible by). Stack: `[left, right] → [result]` (right on top).
    ///
    /// Computes `left % right` with `crate::builtins::arith_mod` (so `Rat`,
    /// `Num` and big-integer operands work) and pushes whether the remainder
    /// is zero. A zero divisor pushes a soft `Failure`
    /// (`X::Numeric::DivideByZero`, from `infix:<%%>`) instead of throwing,
    /// so `grep * %% 0` sees it as false. Junction operands are threaded.
    DivisibleBy,
    /// Infix `!%%` (is not divisible by). Stack: `[left, right] → [result]` (right on top).
    ///
    /// The negation of [`Self::DivisibleBy`]. A zero-divisor `Failure` is
    /// marked handled and reads as false, so `6 !%% 0` is `True` rather than
    /// an exception. Junction operands are threaded.
    NotDivisibleBy,

    // -- Keyword math --
    /// Infix `div` (integer division, floored). Stack: `[left, right] → [result]` (right on top).
    ///
    /// Junction threading, then a user `infix:<div>` candidate (ADR-0071),
    /// then `crate::builtins::int_div` (`src/builtins/arith/int_ops.rs`), the
    /// one floored integer division every `div` form shares (ADR-0118).
    IntDiv,
    /// Infix `mod`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// Junction threading, a user `infix:<mod>` candidate (ADR-0071), then
    /// `crate::builtins::arith_mod`, the same routine as [`Self::Mod`]:
    /// floored for integers, exact for rationals (`7.5 mod 2` is `1.5`).
    IntMod,
    /// Infix `gcd` (greatest common divisor). Stack: `[left, right] → [result]` (right on top).
    ///
    /// A user `infix:<gcd>` candidate first (the only way to give `gcd` a
    /// non-`Int` meaning, e.g. Gaussian integers), otherwise both operands
    /// are reduced to `Int` by `crate::builtins::int_gcd`
    /// (`src/builtins/arith/int_ops.rs`). Junctions are not threaded here.
    Gcd,
    /// Infix `lcm` (least common multiple). Stack: `[left, right] → [result]` (right on top).
    ///
    /// As [`Self::Gcd`], with a user `infix:<lcm>` candidate and
    /// `crate::builtins::int_lcm`.
    Lcm,
    /// Infix `min`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// Shares `min_max_values` with the `[min]` reduction and the routine
    /// form: a user `infix:<min>` candidate first (ADR-0071), an `Any` type
    /// object yields the other operand, a `Failure` operand is passed
    /// through, and otherwise the `cmp` order decides, the left operand
    /// winning a tie.
    InfixMin,
    /// Infix `max`. Stack: `[left, right] → [result]` (right on top).
    ///
    /// The twin of [`Self::InfixMin`] (same `min_max_values` body, the
    /// larger operand by `cmp`, the left one on a tie).
    InfixMax,

    // -- Repetition --
    /// Infix `x` (string repetition). Stack: `[string, count] → [Str]`.
    ///
    /// The left operand is stringified through `.Str` (a user `Str` method
    /// is called); the count is coerced to `Int` and clamped at 0. A bare
    /// `Int` type object as the count warns about an uninitialized value;
    /// `Inf` raises `X::Numeric::CannotConvert`; a `*` count builds a
    /// `WhateverCode`. The result is built by
    /// `crate::builtins::str_prim::repeat`, which returns a repeat strand
    /// rather than copying (ADR-0120).
    StringRepeat,
    /// Infix `xx` (list repetition). Stack: `[item, count] → [Seq]`.
    ///
    /// The compiler wraps a left operand that must be re-evaluated per
    /// repetition (a call-like operand such as `rand xx 3` or
    /// `@a.shift xx 2`; literals and lists are not thunked) in a bare-block
    /// thunk, which this op calls once per repetition; `@a.shift xx N` /
    /// `@a.pop xx N` drain the array in bulk. Otherwise the value is
    /// repeated as is. A finite count up to 10**6 is built eagerly; a
    /// larger one or `xx *` yields a lazy sequence.
    ListRepeat {
        /// Each repetition of a list is a list of its own (`(@a, 2) xx 2`).
        fresh: bool,
    },
    /// Infix `o` / `∘` (function composition). Stack: `[f, g] → [f∘g]`.
    ///
    /// Pushes a new callable that calls `g` and passes its result to `f`
    /// (`compose_callables`). The `∘` spelling is normalized to `o` by the
    /// parser.
    FunctionCompose,

    // -- Mixin --
    /// Infix `but`: a copy of the left operand with the right one mixed in.
    /// Stack: `[value, mixin] → [result]`.
    ///
    /// The right operand is a role (plain, parametric or anonymous), or a
    /// value such as `True` or `42`, which mixes in a role that makes the
    /// matching method return it. The role's `submethod BUILD`/`TWEAK` run,
    /// and a write they make to a caller's lexical is drained back. A class
    /// type object on the left gives a mixin type object (`Int but R` is
    /// `Int+{R}`); mixing a role into a role type object, or a role into a
    /// built-in type object, is an error.
    ///
    /// `tuple` marks a right operand written as a literal list: `but (R1, R2,
    /// "x")` composes each element, all in ONE application (`Int+{R1,R2,<anon|1>}`,
    /// a different type from the `Int+{R1}+{R2}` of two `but`s). A list held
    /// in a variable is a value like any other and mixes in a `List` method.
    ButMixin { tuple: bool },
    // -- Type check --
    /// Infix `isa`: whether the left operand's class has the right operand
    /// in its nominal hierarchy. Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// The right operand is taken as a type name (`Value::isa_check`). Only
    /// the class MRO counts: a role the value merely does is `False` here,
    /// unlike `~~` / `.does`. The compiler's binary-operator table maps an
    /// `isa` infix to this op, but Raku has no such infix and the parser
    /// never produces one (`5 isa Int` is "Two terms in a row", as in
    /// Rakudo), so in practice the op is unreachable; `.isa(T)` is a method
    /// call.
    Isa,
    /// Infix `does` in expression position: mix a role into a value, in
    /// place. Stack: `[target, role] → [result]`.
    ///
    /// Composes the role (or a list of roles) into the target. A
    /// `ContainerRef` target (`$obj.attr.VAR does R`) is composed inside
    /// the cell, so every alias of the container sees the mixin, and the
    /// container itself is pushed. Mixing into a built-in type object is
    /// `X::Does::TypeObject`. Writes a `submethod BUILD`/`TWEAK` makes to a
    /// caller's lexical are drained back. A `does` whose target is a
    /// variable compiles to [`Self::DoesVar`] instead. `tuple` is as for
    /// [`Self::ButMixin`].
    Does { tuple: bool },
    /// `$x does R` in-place mixin. `name_idx` = constant index of the target
    /// variable name; `slot` = compiler-baked local slot for that name (§1.5),
    /// `None` when the target is not a resolvable local (falls back to the
    /// by-name writeback); `is_bareword` = the target was written as a BAREWORD
    /// (`Apple does R`), so the in-place store may have to land in the enum-key
    /// namespace rather than under the plain (sigil-less, hence `$`-scalar-owned)
    /// env key — see `runtime::enum_bare_names` and #7914. `tuple` is as for
    /// [`Self::ButMixin`].
    DoesVar {
        name_idx: u32,
        slot: Option<u32>,
        is_bareword: bool,
        tuple: bool,
    },
    /// The role-initializer test of a `does`/`but` right-hand side `R(v)`:
    /// when the constant at `.0` names a role (a lexical `my role R` through
    /// its binding), push that role's type object; otherwise jump to `.1` (an
    /// absolute op index, as for [`Self::Jump`]). Stack: `[] → [R]` or `[]`.
    ///
    /// Rakudo rewrites a top-level single-argument call on the right of
    /// `does`/`but` to `infix:<does>($obj, R, :value(v))` when `R` names a
    /// type, whatever the role defines (`CALL-ME` included). Whether `R` is a
    /// role is only known at run time here, so the compiler emits both arms:
    /// the fall-through one builds the initializer with
    /// [`Self::MakeRoleInit`], the jump target is the ordinary call.
    JumpIfNotRole(u32, i32),
    /// Build the role application `R => [v]` that `does`/`but` consume from
    /// the role and its initializer value. Stack: `[R, v] → [R => [v]]`. See
    /// [`Self::JumpIfNotRole`].
    MakeRoleInit,

    // -- Pair --
    /// Build a data-minted Pair (ADR-0021 I2): always the positional
    /// (`ValuePair`) flavour. Used by every fat-arrow `a => b` compile
    /// EXCEPT argument-position named-arg synthesis, which uses
    /// `MakeNamedArg` instead.
    MakePair,
    /// Build a named-argument-flavour Pair (ADR-0021 I2/I3): emitted only
    /// by compiled argument-position synthesis (a literal `key => value` /
    /// `:key(value)` written directly in an argument list, or a Capture
    /// literal's named-lane element `\(:$a)`) that intends the in-band
    /// named marker to reach the callee's binder. Same payload and runtime
    /// shape as `MakePair` (pop value, pop key, push a Pair) — only the
    /// resulting flavour differs. `readonly` records a plain readonly scalar
    /// parameter operand, whose binding remains readonly through transport.
    ///
    /// `lazy` (#19384) is set only for a `:$var` argument of a `CallMethodMut`
    /// site: the Pair keeps the `WrapVarRef`-tagged value as it is instead of
    /// promoting the variable to a shared cell. The call op resolves it before
    /// anything else reads the arguments (`vm_lazy_named_args`): the default
    /// constructor takes the variable's value, every other callee gets the
    /// shared cell exactly as an eager `MakeNamedArg` would have built it.
    MakeNamedArg { readonly: bool, lazy: bool },
    /// Convert Pair(k,v) → ValuePair(Str(k),v) so it's treated as positional arg
    ContainerizePair,

    // -- Bitwise --
    /// Infix `+&` (integer bitwise AND). Stack: `[left, right] → [Int]` (right on top).
    ///
    /// A `Failure` operand throws its exception rather than coercing to 0.
    /// The operands are numified and combined by `crate::builtins::int_bitop`
    /// (`src/builtins/arith/int_ops.rs`, ADR-0118), two's complement on big
    /// integers too. Junctions are not threaded here.
    BitAnd,
    /// Infix `+|` (integer bitwise OR). Stack: `[left, right] → [Int]` (right on top). As [`Self::BitAnd`].
    BitOr,
    /// Infix `+^` (integer bitwise XOR). Stack: `[left, right] → [Int]` (right on top). As [`Self::BitAnd`].
    BitXor,
    /// Infix `+<` (integer shift left). Stack: `[left, right] → [Int]` (right on top).
    ///
    /// `crate::builtins::int_shift_left`: an `Int` left shift always goes
    /// through a big integer, so it never overflows. A `Failure` operand
    /// throws.
    BitShiftLeft,
    /// Infix `+>` (integer arithmetic shift right). Stack: `[left, right] → [Int]` (right on top).
    /// `crate::builtins::int_shift_right`; a `Failure` operand throws.
    BitShiftRight,
    /// Infix `?|` (boolean OR, both operands evaluated). Stack: `[left, right] → [Bool]` (right on top).
    BoolBitOr,
    /// Infix `?&` (boolean AND, both operands evaluated). Stack: `[left, right] → [Bool]` (right on top).
    BoolBitAnd,
    /// Infix `?^` (boolean XOR). Stack: `[left, right] → [Bool]` (right on top).
    BoolBitXor,
    /// Infix `~&` (string bitwise AND). Stack: `[left, right] → [Str]`.
    ///
    /// ANDs corresponding *codepoints* (not bytes), truncating to the shorter
    /// operand, with NFC normalization; two `Buf` operands are combined
    /// bytewise. Shares `str_bitwise_op` with the `infix:<~&>` routine.
    StrBitAnd,
    /// Infix `~|` (string bitwise OR). Stack: `[left, right] → [Str]`. As
    /// [`Self::StrBitAnd`], but padding to the longer operand.
    StrBitOr,
    /// Infix `~^` (string bitwise XOR). Stack: `[left, right] → [Str]`. As
    /// [`Self::StrBitAnd`], but padding to the longer operand.
    StrBitXor,
    /// Infix `~<` (string shift left). Stack: `[string, count] → [Str]`.
    ///
    /// Treats the left operand's bytes as a big-endian bit string and
    /// shifts it left by `count` bits, appending zero bits (`"a" ~< 8` is
    /// `"a\0"`). A negative count counts as 0. Reached only through the
    /// compound assignment `$s ~<= 8`: the bare `~<` infix does not parse
    /// (Rakudo reports it as not yet implemented).
    StrShiftLeft,
    /// Infix `~>` (string shift right). Stack: `[string, count] → [Str]`.
    /// As [`Self::StrShiftLeft`], dropping the low-order `count` bits
    /// (`"aa" ~> 8` is `"a"`). Reached only through `$s ~>= 8`.
    StrShiftRight,

    // -- Set operations --
    /// Infix `∈` / `(elem)`: whether the left operand is an element of the
    /// right one. Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Junction operands are threaded and a user `infix:<(elem)>` candidate
    /// gets first refusal. The membership test is `set_contains`: a key
    /// lookup on a `Set`/`Bag`/`Mix`/`Hash` right operand, and a scan (by
    /// `===` identity) of any other list-like right operand.
    SetElem,
    /// Infix `∋` / `(cont)`: whether the left operand contains the right one.
    /// Stack: `[left, right] → [Bool]` (right on top). [`Self::SetElem`] with the operands swapped (a user
    /// `infix:<(cont)>` candidate is tried first).
    SetCont,
    /// Infix `∪` / `(|)` (union: the larger weight of each key). Stack: `[left, right] → [QuantHash]` (right on top).
    ///
    /// The six binary set operators share one body,
    /// `runtime::set_op_values` (`src/runtime/utils/set_algebra.rs`), which
    /// the `[op]` reduction and `&infix:<op>` use too (#9451). A user
    /// candidate under the source spelling is tried first (ADR-0071). The
    /// payload is true for Unicode, false for ASCII. Both
    /// operands are promoted to the higher of their levels, `Set` < `Bag` <
    /// `Mix`, and the result takes that level and the left operand's
    /// mutability (a `SetHash` operand gives a `SetHash`).
    SetUnion(bool),
    /// Infix `⊎` / `(+)` (baggy addition: the sum of the weights). Stack: `[left, right] → [QuantHash]` (right on top).
    ///
    /// The six binary set operators share one body,
    /// `runtime::set_op_values` (`src/runtime/utils/set_algebra.rs`), which
    /// the `[op]` reduction and `&infix:<op>` use too (#9451). A user
    /// candidate under the source spelling is tried first (ADR-0071). The
    /// payload is true for Unicode, false for ASCII. Both
    /// operands are promoted to the higher of their levels, `Set` < `Bag` <
    /// `Mix`, and the result takes that level and the left operand's
    /// mutability (a `SetHash` operand gives a `SetHash`). `(+)` starts at `Bag`, so two `Set`s give a `Bag`.
    SetAddition(bool),
    /// Infix `∩` / `(&)` (intersection: the smaller weight of each key both
    /// sides hold). Stack: `[left, right] → [QuantHash]` (right on top).
    ///
    /// The six binary set operators share one body,
    /// `runtime::set_op_values` (`src/runtime/utils/set_algebra.rs`), which
    /// the `[op]` reduction and `&infix:<op>` use too (#9451). A user
    /// candidate under the source spelling is tried first (ADR-0071). The
    /// payload is true for Unicode, false for ASCII. Both
    /// operands are promoted to the higher of their levels, `Set` < `Bag` <
    /// `Mix`, and the result takes that level and the left operand's
    /// mutability (a `SetHash` operand gives a `SetHash`).
    SetIntersect(bool),
    /// Infix `⊍` / `(.)` (baggy multiplication: the product of the weights
    /// of each key both sides hold). Stack: `[left, right] → [QuantHash]` (right on top).
    ///
    /// The six binary set operators share one body,
    /// `runtime::set_op_values` (`src/runtime/utils/set_algebra.rs`), which
    /// the `[op]` reduction and `&infix:<op>` use too (#9451). A user
    /// candidate under the source spelling is tried first (ADR-0071). The
    /// payload is true for Unicode, false for ASCII. Both
    /// operands are promoted to the higher of their levels, `Set` < `Bag` <
    /// `Mix`, and the result takes that level and the left operand's
    /// mutability (a `SetHash` operand gives a `SetHash`). `(.)` starts at `Bag`, like `(+)`.
    SetMultiply(bool),
    /// Infix `∖` / `(-)` (set difference: the left weight less the right
    /// one). Stack: `[left, right] → [QuantHash]` (right on top).
    ///
    /// The six binary set operators share one body,
    /// `runtime::set_op_values` (`src/runtime/utils/set_algebra.rs`), which
    /// the `[op]` reduction and `&infix:<op>` use too (#9451). A user
    /// candidate under the source spelling is tried first (ADR-0071). The
    /// payload is true for Unicode, false for ASCII. Both
    /// operands are promoted to the higher of their levels, `Set` < `Bag` <
    /// `Mix`, and the result takes that level and the left operand's
    /// mutability (a `SetHash` operand gives a `SetHash`).
    SetDiff(bool),
    /// Infix `⊖` / `(^)` (symmetric difference: the distance between the
    /// weights). Stack: `[left, right] → [QuantHash]` (right on top).
    ///
    /// The six binary set operators share one body,
    /// `runtime::set_op_values` (`src/runtime/utils/set_algebra.rs`), which
    /// the `[op]` reduction and `&infix:<op>` use too (#9451). A user
    /// candidate under the source spelling is tried first (ADR-0071). The
    /// payload is true for Unicode, false for ASCII. Both
    /// operands are promoted to the higher of their levels, `Set` < `Bag` <
    /// `Mix`, and the result takes that level and the left operand's
    /// mutability (a `SetHash` operand gives a `SetHash`).
    SetSymDiff(bool),
    /// Infix `⊆` / `(<=)` (subset or equal). Stack: `[left, right] → [Bool]` (right on top).
    ///
    /// Both operands are read as QuantHashes (`quant_hash_subset`), weights
    /// included: every key of the left side must be on the right side with
    /// at least the same weight. Junctions are not threaded here.
    SetSubset,
    /// Infix `⊇` / `(>=)` (superset or equal). Stack: `[left, right] → [Bool]` (right on top). [`Self::SetSubset`]
    /// with the operands swapped.
    SetSuperset,
    /// Infix `⊂` / `(<)` (strict subset). Stack: `[left, right] → [Bool]` (right on top). As [`Self::SetSubset`], and
    /// the two sides must differ.
    SetStrictSubset,
    /// Infix `⊃` / `(>)` (strict superset). Stack: `[left, right] → [Bool]` (right on top). [`Self::SetStrictSubset`]
    /// with the operands swapped.
    SetStrictSuperset,
    /// Build a two-element `any` junction. Stack: `[left, right] →
    /// [Junction]`.
    ///
    /// Never flattens a junction operand: `merge_junction` wraps exactly the
    /// two values. Emitted for a two-operand infix `a | b` and for the
    /// sequential metaoperator `S|`; a chain of three or more (`a | b | c`)
    /// compiles to [`Self::JunctionAnyN`] instead, which is also the only
    /// form that consults a user `infix:<|>`.
    JunctionAny,
    /// Build a two-element `all` junction, as [`Self::JunctionAny`]: infix
    /// `a & b` and `S&`; longer chains use [`Self::JunctionAllN`].
    JunctionAll,
    /// Build a two-element `one` junction, as [`Self::JunctionAny`]: infix
    /// `a ^ b` and `S^`; longer chains use [`Self::JunctionOneN`].
    JunctionOne,
    /// Infix `|` over a chain of three or more operands (`a | b | c`):
    /// build an `any` junction.
    /// Stack: `[v1, …, vN] → [Junction]`.
    ///
    /// The operand is `N`, the number of chain operands the compiler
    /// flattened; that many values are popped (the first operand deepest).
    /// When a user `infix:<|>` candidate matches, it is called ONCE with all
    /// `N` values (list associativity) and its result is pushed; otherwise
    /// the junction holds the values in order.
    JunctionAnyN(u32),
    /// Infix `&` over a whole chain: build an `all` junction from the `N`
    /// popped values, or call a user `infix:<&>` once with all of them. See
    /// [`Self::JunctionAnyN`].
    JunctionAllN(u32),
    /// Infix `^` over a whole chain: build a `one` junction from the `N`
    /// popped values, or call a user `infix:<^>` once with all of them. See
    /// [`Self::JunctionAnyN`].
    JunctionOneN(u32),

    // -- Sequence --
    /// Infix `…` / `...` (and `…^` / `...^`): the sequence operator. Stack:
    /// `[seeds, limit] → [Seq]`.
    ///
    /// The left operand holds the seed values and any generator closure; the
    /// right one is the end point or end matcher (`*` for none). Both are
    /// handed to `eval_sequence_values`, which deduces an arithmetic or
    /// geometric progression from the seeds, or runs the closure. The
    /// result is normally a lazy `Seq`; a finite sequence it answers eagerly
    /// is wrapped into one.
    Sequence {
        /// `true` for `...^`, which leaves out the end point.
        exclude_end: bool,
    },

    // -- Control flow --
    /// No-op label marker for `goto`.
    Label(u32),
    /// Jump to `Label` by runtime-evaluated name on stack.
    Goto,
    /// Unconditional jump. Stack: `[] → []`.
    ///
    /// The operand is the absolute index of the target op in this chunk's
    /// `ops` (not a relative offset); the compiler emits it as `Jump(0)` and
    /// back-patches the target once it is known. Emitted to skip over the
    /// `else` arm of a conditional and to leave a short-circuit operator
    /// (`andthen`, `orelse`) once its value is decided.
    Jump(i32),
    /// Pop a value and jump if it is false. Stack: `[cond] → []`.
    ///
    /// The operand is an absolute op index, as for [`Self::Jump`]. Truthiness
    /// is Raku's `.Bool` (a user class's own `Bool` method is called). A
    /// `Failure` tested here is marked handled, both the popped value and a
    /// `Dup`ed original left below it, so `$f && ...` does not later throw
    /// it as unhandled. Emitted for `if`/`unless`/`while`/ternary conditions
    /// and for `&&`/`and`, where it follows a `Dup` so the left operand
    /// survives as the result when it is false.
    JumpIfFalse(i32),
    /// Jump if the top of the stack is true, WITHOUT popping it. Stack:
    /// `[cond] → [cond]`.
    ///
    /// The operand is an absolute op index, as for [`Self::Jump`]. Keeping
    /// the value is what `||`/`or` need: a true left operand *is* the
    /// result, so the jump lands past the right operand with it still on the
    /// stack, and the fall-through path `Pop`s it before evaluating the
    /// right-hand side. A `Failure` tested here is marked handled, as in
    /// [`Self::JumpIfFalse`].
    JumpIfTrue(i32),
    /// Jump if top of stack is not nil/defined (without popping)
    JumpIfNotNil(i32),
    /// Call .defined on top of stack, replace with Bool result
    CallDefined,

    // -- Logical --
    /// Logical XOR: pops two values, returns truthy one if exactly one is truthy, else Nil/falsy
    XorXor,

    // -- Stack manipulation --
    /// Push a copy of the top of the stack. Stack: `[v] → [v, v]`.
    ///
    /// The copy is a `Value` clone, so a container on the stack is shared,
    /// not deep-copied. Emitted wherever a value is needed twice: an
    /// assignment used as an expression, the left operand of a
    /// short-circuit operator (tested and kept), a `given`/`with` topic
    /// that also binds a placeholder.
    Dup,
    /// Pop `v` and put it in place of the `n`th entry from the top of what is
    /// left: `ReplaceBelow(2)` is `[a, b, v] → [v, b]`. An entry that is a
    /// container already shows every later write and stays.
    ///
    /// Emitted after the operands of a call or operator whose later operand
    /// writes the variable an earlier one read (#23322).
    ReplaceBelow(u32),
    /// Replace the entry `n` below the top of the stack by the value its
    /// container holds: `DecontBelow(1)` is `[c, v] → [value of c, v]`. An
    /// entry that is no container stays.
    ///
    /// Emitted after the elements of `[...]` when one of them handed out its
    /// container to show a later one's write (#23342).
    DecontBelow(u32),
    /// Discard the top of the stack. Stack: `[v] → []`.
    ///
    /// A lazy list popped here is forced first, since discarding it is sink
    /// context and a sunk `gather`/`map` must still run for its side
    /// effects. Emitted after an expression statement whose value is unused
    /// and to drop compiler temporaries; see also `SinkPop` for the
    /// statement-level sink that also calls a user `sink` method.
    Pop,
    /// The right-hand side of a list-assigning declaration
    /// (`my ($a, $b) = EXPR`): pops `EXPR`'s value and pushes the list the
    /// declaration's staging array is assigned from. One level of itemization
    /// is removed (an itemized Array or List iterates as its elements, as
    /// Rakudo's `List.STORE` does); any other value passes through. The
    /// single-argument form of the `__mutsu_list_assign_rhs` helper, which the
    /// compiler emits as this op instead of a by-name call
    /// (`Interpreter::list_assign_rhs_value` is the one implementation).
    ListAssignRhs,
    /// A step of a list assignment with a slice among its targets whose
    /// width the source does not say (`(@a[@i], $b) = …`).
    ListAssignStep(ListAssignStep),
    /// Mark a sunk `start` promise for Raku's deferred unhandled-exception
    /// diagnostic, then let the following `SinkPop` discard its value.
    MarkPromiseSink,
    /// The `start` statement prefix: pop the block and push the Promise that
    /// runs it (`Interpreter::builtin_start`). Its own op rather than a call
    /// by name, so no lexical `&start` or user `sub start` shadows it (#20441).
    StartPrefix,
    /// Pop with sink context — throws unhandled Failures.
    /// The first bool (`user_sink`) is `true` when the sunk value is a
    /// syntactically fresh rvalue (e.g. a method call / `Foo.new`) that may
    /// invoke a user-defined `sink` method; `false` for bare variables /
    /// function-call returns whose values are (or may be) container-wrapped
    /// and must not auto-sink (Raku does not sink container-wrapped values).
    /// The second bool (`may_explode_failure`) is `false` only for a bare
    /// container read (`$f;`, `@a;`, `%h;`): Raku's optimizer recognizes a
    /// pure variable mention as "Useless use ... in sink context" and never
    /// actually forces it, so a stored unhandled `Failure` must not explode
    /// merely because the bare mention was reached — Raku decides a
    /// Failure's fate at *construction* time (throwing immediately there
    /// under `use fatal`, matched by the various `self.module.fatal_mode`
    /// assignment-time checks), not by re-examining it at every later
    /// mention. Every other sunk shape (fresh calls, method calls, `sink`
    /// prefix, ...) keeps `true`, matching prior behavior.
    SinkPop(bool, bool),
    /// [`OpCode::SinkPop`] for the value of a statement call to the routine
    /// named by constant `name_idx` (`g;`, #11537). A user `sink` method of
    /// the value runs when the callee hands back a decontainerized value: a
    /// routine that is not `is rw`/`is raw`/`return-rw`, whose result is
    /// implicit and not a readonly parameter
    /// (`RoutineBodyFacts::result_is_decontainerized`). The callee is
    /// resolved only once a value with a user `sink` is in hand. Otherwise as
    /// `SinkPop(false, true)`.
    SinkPopCall(u32),
    /// [`OpCode::SinkPop`] for a statement that calls the topic
    /// (`.(args);`, `.(Type) for @blocks`): a Proxy the call hands back is
    /// not FETCHed, as rakudo's method-form call on `$_` leaves it alone
    /// (#17500), while a user `sink` method still runs.
    SinkPopKeepProxy(bool, bool),
    /// Pop the value of an assignment used as a statement (`%h{$k} = ...;`,
    /// `@a[$i] = ...;`). Rakudo treats assignment statements as wanted, not
    /// sunk: an assigned unhandled Failure is stored, never thrown — except
    /// under `use fatal`, where it still explodes. Unlike `SinkPop` this arm
    /// must not force lazy values or run user `sink` methods either.
    SinkPopAssign,
    /// After a method call that sets `$/` (`.match`, `.subst`,
    /// `.subst-mutate`) in a scope with a `my $/` of its own: the method
    /// wrote the routine's `$/` by name, and this takes it over into the
    /// slot. A `$/` parameter, which is read-only, keeps its value.
    TakeMatchVar,
    /// Statement-prefix `quietly`: push a warning-suppression frame so any
    /// warning raised while evaluating the following expression is silenced
    /// (the warn still resumes in place with its resume value, matching Raku's
    /// CONTROL/CX::Warn `.resume`). Balanced by `WarnSuppressPop`. Unlike the
    /// `quietly(&block)` builtin, this runs the guarded expression INLINE in the
    /// current lexical scope, so `quietly my $x = ...` leaks `$x` to the
    /// enclosing scope as Raku requires.
    WarnSuppressPush,
    /// Pop the warning-suppression frame pushed by `WarnSuppressPush`.
    WarnSuppressPop,
    /// Peek the top of stack (without popping) and throw it if it is an
    /// unhandled Failure. Used at the tail of a try/CATCH body so a trailing
    /// `fail`/Failure value is thrown into the block's CATCH handler while a
    /// normal trailing value is retained as the block's return value.
    ThrowIfFailure,

    // -- Range creation --
    /// Infix `..` (inclusive range). Stack: `[min, max] → [Range]`.
    ///
    /// `build_range_value`, shared with the metaop forms (`Z..`, `X..`),
    /// picks the representation from the endpoints: a compact integer range,
    /// or a generic range that keeps `Num`/`Rat`/`Str` endpoints (a `-Inf`
    /// start stays a `Num`). A list endpoint numifies to its element count,
    /// so `0 .. @a` ends at `@a.elems`.
    MakeRange,
    /// Infix `..^` (excluding the end point). Stack: `[min, max] → [Range]`.
    /// As [`Self::MakeRange`].
    MakeRangeExcl,
    /// Infix `^..` (excluding the start point). Stack: `[min, max] →
    /// [Range]`. As [`Self::MakeRange`].
    MakeRangeExclStart,
    /// Infix `^..^` (excluding both end points). Stack: `[min, max] →
    /// [Range]`. As [`Self::MakeRange`].
    MakeRangeExclBoth,

    // -- Composite --
    /// Build a `List` from `n` stack values. Stack: `[v1, …, vn] → [List]`.
    ///
    /// The operand is the number of values popped (the first element
    /// deepest). Emitted for a comma list, `(a, b, c)`, and for compiler
    /// lists (`start … xx N`, shape dimensions, the keys of a subscript).
    /// A user list-associative `infix:<,>` is called with all the values
    /// instead, when one is in scope. A `Slip` element is spliced in, a
    /// scalar variable element keeps its container (so the List aliases it),
    /// and a lone lazy element keeps the list lazy. See
    /// [`Self::MakeRealArray`] for the `[...]` form.
    MakeArray(u32),
    /// [`Self::MakeArray`] for the list a `for` loop that writes its items runs
    /// over (`for $buf[0], $buf[1] { $_ = 9 }`): a reference to a `Buf` element
    /// or a QuantHash weight stays one, where every other list literal takes
    /// the value it reads (#23213).
    MakeArrayOfRefs(u32),
    /// Like MakeArray but creates a true Array (from [...] literals) instead of a List.
    MakeRealArray(u32),
    /// Like MakeRealArray but never flattens a single element (from `[x,]` trailing comma).
    MakeRealArrayNoFlatten(u32),
    /// `[$x]`: one element while `$x` is a Scalar, the elements of what `$x`
    /// holds when no Scalar is around it (a topic, a `:=` binding), as
    /// [`Self::ItemizeVar`] decides for `@a = $x`. Stack: `[value] → [Array]`.
    MakeRealArrayOfVar { name_idx: u32, slot: Option<u32> },
    /// Build a `Hash` from `n` key/value pairs pushed flat. Stack:
    /// `[k1, v1, …, kn, vn] → [Hash]`.
    ///
    /// The operand is the number of *pairs*, so `2 * n` values are popped.
    /// Emitted for a hash literal whose keys are known at compile time
    /// (`{ a => 1, :b }`; a bare `:b` has value `True`). A type-object key
    /// warns and stringifies; each value is itemized into its own `Scalar`,
    /// and a `Proxy` value is FETCHed. Under `use fatal` a `Failure` among the
    /// keys or values throws.
    MakeHash(u32),
    /// Build a Hash from `count` Pair values on the stack (from `%(k=>v, ...)` syntax).
    MakeHashFromPairs(u32),
    /// Create a Capture from `count` items on stack. Pair values become named args,
    /// non-Pair values become positional args. `slips` has bit `i` set when item
    /// `i` is a `|EXPR`, whose Slip is flattened; one past the 32nd item is
    /// flattened whatever it is.
    MakeCapture { count: u32, slips: u32 },

    // -- I/O --
    /// The `say` statement. Stack: `[a1, …, an] → []` (`n` = the operand, the
    /// number of argument expressions).
    ///
    /// Each argument is followed by [`Self::DeSlip`], so a Slip value stays one
    /// argument. All four output ops call `render_output`, the renderer the
    /// routine forms (`&say(...)`) share: Slips are flattened and Proxies FETCHed,
    /// an unhandled `Failure` throws, and `say`/`note` render `.gist` while
    /// `put`/`print` render `.Str`. `say` writes to `$*OUT` with a trailing
    /// newline.
    Say(u32),
    /// The `put` statement: `.Str` of each argument to `$*OUT`, plus a newline.
    /// Stack: `[a1, …, an] → []`. See [`Self::Say`]. A lone Junction argument
    /// prints one line per eigenstate.
    Put(u32),
    /// The `print` statement: `.Str` of each argument to `$*OUT`, with no
    /// newline. Stack: `[a1, …, an] → []`. See [`Self::Say`].
    Print(u32),
    /// The `note` statement: `.gist` of each argument to `$*ERR`, plus a newline;
    /// with no arguments it prints `Noted`. Stack: `[a1, …, an] → []`. See
    /// [`Self::Say`].
    Note(u32),

    // -- Calls (args compiled to bytecode, dispatch delegated to interpreter) --
    /// Expression-level function call: pop `arity` args, call name, push result.
    CallFunc {
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        /// Bitmask of argument positions written as a LITERAL, one bit per
        /// position (bit 0 = first argument; positions past 31 are never
        /// marked). A literal has no source variable, so
        /// `unwrap_varref_for_dispatch` finds no `var_type` for it and multi
        /// dispatch ranked the boxed candidate at distance 0 — `multi d(int)`
        /// / `multi d(Int)` called as `d(5)` answered `Int` where rakudo
        /// answers `int`. Literal-ness is a compile-time fact about the call
        /// SITE (rakudo agrees: `"7".Int` is an in-range boxed `Int` at
        /// runtime and correctly picks `Int`), so it has to be baked here.
        /// A plain `u32` rather than a fifth `arg_sources` entry shape: the
        /// arg-sources constant is elided whenever every position is `NIL`,
        /// which is nearly every call site, so marking literals there would
        /// materialize it — and pay its per-call decode — crate-wide, to serve
        /// a ranking step that only runs when a `multi` declares both a native
        /// and a boxed candidate.
        literal_native_args: u32,
        /// Every argument's type is known at compile time (a literal, a type
        /// object, a variable declared with a type) and there is no named or
        /// flattened argument -- the call shape rakudo's optimizer checks
        /// statically. Only such a call reports a binding failure as the
        /// compile-time `X::TypeCheck::Argument` ("Calling f(Str) will never
        /// work with declared signature ..."); any other call keeps the
        /// run-time `X::TypeCheck::Binding::Parameter` (#10640). See
        /// `Compiler::static_arg_types`.
        static_arg_types: StaticArgTypes,
    },
    /// An `nqp::` VALUE op (`nqp::add_i`, `nqp::ordat`, `nqp::atpos_i`, ...)
    /// with a fixed, all-positional argument list: pop `arity` operands, run
    /// the op, push its result.
    ///
    /// `nqp::` is a reserved namespace holding compiler-known primitives, so
    /// which op a call site means is settled at COMPILE time — `id` is a dense
    /// index into `runtime/nqp_op_ids`'s registry, resolved once by
    /// `try_compile_nqp_value_op`. The `CallFunc` this replaces re-derived it
    /// per execution from the callee string, and then paid the generic call
    /// protocol (argument spreading, `VarRef` unwrapping, callsite-line
    /// sanitizing, `Proxy` auto-FETCH — four `Vec`s) for operands an nqp op
    /// never uses any of it on. In NQP/Rakudo this is a `QAST::Op` node that
    /// becomes a single MoarVM instruction; this is the same idea one level up.
    ///
    /// Only the fixed-arity, all-positional shape compiles to this: a `|EXPR`
    /// spread or a named argument keeps the `CallFunc` path, as does any op
    /// name the registry does not know (which is also what keeps an unknown
    /// `nqp::` name failing loudly, from the one dispatch chain that raises
    /// that error).
    NqpOp {
        /// Dense registry index (`runtime::nqp_op_ids::nqp_op_id`).
        id: u16,
        /// Operand count on the stack. `u8` because the widest nqp op takes 5.
        arity: u8,
    },
    /// `nqp::getattr` / `bindattr` (and their `_i`/`_n`/`_s` forms, and
    /// `p6bindattrinvres`) whose attribute-name operand is a string literal
    /// (ADR-0121 D3). The name was interned and twigil-stripped when the site
    /// was compiled, so no operand of the stack is the name: a read pops the
    /// class operand and the object, a bind pops the value, the class operand
    /// and the object. The class operand is evaluated for its effects and
    /// ignored, as the generic op ignores it; a bareword class operand is not
    /// on the stack at all but resolved by the site, which remembers it. Otherwise the same work as
    /// [`OpCode::NqpOp`], which is what every other attribute-op site keeps.
    NqpAttrC(Box<crate::opcode_sites::NqpAttrCSite>),
    /// `nqp::create(Bareword)` (ADR-0121 D3): the class operand compiled to a
    /// lone `GetBareWord` and is resolved by the site, which remembers a type
    /// object named by the bareword's own spelling for one registry write
    /// generation. Nothing is on the stack. Otherwise the same work as
    /// [`OpCode::NqpOp`], which every other `create` site keeps.
    NqpCreateC(Box<crate::opcode_sites::ClassOperandSite>),
    /// `nqp::istype(EXPR, Type)` whose type operand compiled to a lone
    /// `LoadConst` of a type object: the tested value is on the stack, the
    /// type is the site's, and the site keeps a copy of the type-check memo's
    /// answer per built-in receiver kind (`crate::nqp_istype_site`).
    /// Otherwise the same work as [`OpCode::NqpOp`] for `nqp::istype`.
    NqpIsTypeC(Box<crate::nqp_istype_site::NqpIsTypeSite>),
    /// Expression-level function call whose literal named args travel
    /// out-of-band: `arity` values on the stack, of which the positions
    /// listed in `CompiledCode::named_arg_specs[spec_idx]` are named-arg
    /// VALUES (no Pair boxing at the call site). The light-call fast path
    /// binds them by `Symbol`; every other dispatch route materializes the
    /// Pairs in place on the stack and delegates to the `CallFunc` logic.
    CallFuncNamed {
        name_idx: u32,
        arity: u32,
        spec_idx: u32,
        arg_sources_idx: Option<u32>,
        /// Bitmask of argument positions written as a LITERAL, one bit per
        /// position (bit 0 = first argument; positions past 31 are never
        /// marked). A literal has no source variable, so
        /// `unwrap_varref_for_dispatch` finds no `var_type` for it and multi
        /// dispatch ranked the boxed candidate at distance 0 — `multi d(int)`
        /// / `multi d(Int)` called as `d(5)` answered `Int` where rakudo
        /// answers `int`. Literal-ness is a compile-time fact about the call
        /// SITE (rakudo agrees: `"7".Int` is an in-range boxed `Int` at
        /// runtime and correctly picks `Int`), so it has to be baked here.
        /// A plain `u32` rather than a fifth `arg_sources` entry shape: the
        /// arg-sources constant is elided whenever every position is `NIL`,
        /// which is nearly every call site, so marking literals there would
        /// materialize it — and pay its per-call decode — crate-wide, to serve
        /// a ranking step that only runs when a `multi` declares both a native
        /// and a boxed candidate.
        literal_native_args: u32,
        /// See `CallFunc::static_arg_types`.
        static_arg_types: StaticArgTypes,
    },
    /// Method call: pop `arity` args + target, call method, push result.
    CallMethod {
        name_idx: u32,
        arity: u32,
        modifier_idx: Option<u32>,
        /// When true, the method name was quoted (e.g. `."DEFINITE"()`),
        /// bypassing pseudo-method macros.
        quoted: bool,
        /// Optional arg sources for `is rw` parameter writeback support.
        arg_sources_idx: Option<u32>,
    },
    /// Method call with writeback: target is a variable that may be mutated.
    /// Fast path for @arr.push(val) — directly appends to the array Arc,
    /// bypassing full method dispatch. Stack: `[val] -> [array]`.
    ArrayPush {
        target_name_idx: u32,
        /// The declaration slot for a lexical target, when available. The
        /// name-keyed env mirror can lag behind a variable trait (for example
        /// `my @q is Queue`), so the slot is authoritative for deciding
        /// whether the array fast path is valid.
        target_slot: Option<u32>,
        /// When the pushed argument is a bare container variable (`@a.push(@b)` /
        /// `@a.push(%h)`), this carries that source variable's name. The pushed
        /// element then shares a `ContainerRef` cell with the source, so later
        /// mutations of the source (`@b.push(4)`, `@b = (...)`) propagate to the
        /// stored element — Raku's non-flattening `**@` slurpy stores the
        /// container itself, not a snapshot. `None` for scalar / expression args.
        value_source_idx: Option<u32>,
    },
    /// A method call whose invocant is a named variable: `$x.m(...)`,
    /// `@a.push(...)`, `%h.m`, `&f.m`, a bareword or `(my $x).m`. Stack:
    /// `[target, a1, …, an] → [result]` (`n` = `arity`, last argument on top).
    ///
    /// Despite the name it is used for every call on a variable, not only
    /// mutating ones: knowing the receiver's name (`target_name_idx`) is what
    /// lets a method that rebinds or mutates the variable (`.push`, `.=`, an
    /// `is rw` invocant) write through to it. Dispatch tries the accessor lane,
    /// then native mutator fast paths (Array/Hash/Buf `push`/`pop`/...), then
    /// compiled-method dispatch, and finally the runtime slow path
    /// `call_method_mut_with_values`. After the call the receiver's slot is
    /// refreshed from `env` only if the call actually rebound it. A method not
    /// found on a `Nil` receiver yields `Nil`. `@a[i].pop` stores the element in
    /// a temporary first and names that temporary as the receiver.
    CallMethodMut {
        name_idx: u32,
        arity: u32,
        target_name_idx: u32,
        /// The receiver binding resolved at this call site; None for a free name.
        target_slot: Option<u32>,
        modifier_idx: Option<u32>,
        /// When true, the method name was quoted (e.g. `."DEFINITE"()`),
        /// bypassing pseudo-method macros.
        quoted: bool,
        /// Optional arg sources for `is rw` parameter writeback support.
        arg_sources_idx: Option<u32>,
        /// The site's literal named arguments that travel out-of-band
        /// (`CompiledCode::named_arg_specs`): their stack positions hold the
        /// bare VALUES, and no Pair was built for them. A site-entry step
        /// builds the Pairs in place unless a lane consumes the values by key
        /// first (`vm_method_named_args`), so every other reader of the
        /// arguments sees exactly what a `MakeNamedArg` would have built.
        named_spec_idx: Option<u32>,
    },
    /// Dynamic method call: method name is evaluated at runtime.
    /// Stack layout: [target, name_value, arg0, arg1, ...]
    CallMethodDynamic {
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        /// ADR-0054 S3: `|EXPR` positions (and, incidentally, rw-arg source
        /// names) baked the same way `CallMethod`'s does.
        arg_sources_idx: Option<u32>,
    },
    /// Dynamic method call on a variable target (allows mutation/writeback).
    /// Stack layout: [target, name_value, arg0, arg1, ...]
    CallMethodDynamicMut {
        arity: u32,
        target_name_idx: u32,
        /// The receiver binding resolved at this call site; None for a free name.
        target_slot: Option<u32>,
        modifier_idx: Option<u32>,
        quoted: bool,
        /// ADR-0054 S3: `|EXPR` positions (and, incidentally, rw-arg source
        /// names) baked the same way `CallMethodMut`'s does.
        arg_sources_idx: Option<u32>,
    },
    /// Run a block as a scope with its phasers: a statement-position bare
    /// `{ ... }`, synthesized `if`/loop bodies, phaser-bearing blocks and routine
    /// bodies. Stack: `[] → []` plus whatever the body leaves.
    ///
    /// Layout, all absolute op indices, with execution resuming at `end`:
    /// `[ip+1, pre_end)` PRE, `[pre_end, enter_end)` ENTER,
    /// `[enter_end, body_end)` the body, `[keep_start, undo_start)` the success
    /// queue (LEAVE and KEEP, reverse textual order), `[undo_start, post_start)`
    /// the failure queue (LEAVE and UNDO), `[post_start, end)` POST. A plain block
    /// has all phaser ranges empty. The op opens a block env tier (merging back
    /// only by-name writes), resets the slots the block declared (`state` slots
    /// excepted), restores the routine registry, sets `$!` for LEAVE/UNDO and
    /// `$_`/`$!` for POST, and re-raises the body's error after the phasers run.
    /// `is_bare_block` pushes an anonymous call frame so backtraces show the
    /// block.
    BlockScope {
        pre_end: u32,
        enter_end: u32,
        body_end: u32,
        keep_start: u32,
        undo_start: u32,
        post_start: u32,
        end: u32,
        /// True when this scope is a genuine bare block statement (`{ ... }`)
        /// from source, as opposed to a synthesized control-flow body (if/while/
        /// loop branch) or a routine/do-block body. A genuine bare block is a
        /// callframe in Raku, so it must contribute an anonymous frame to a
        /// backtrace captured while executing inside it.
        is_bare_block: bool,
        /// True for the body of a routine that does not return a container
        /// (no `is rw`/`is raw`/`return-rw`): its tail value is decontainerized
        /// before the LEAVE/KEEP queue runs, so a phaser that writes through
        /// the container the tail left on the stack cannot change what the
        /// caller reads (#15491).
        decont_result: bool,
    },
    /// Lightweight block scope for an `if`/`unless`/`else` branch body that
    /// declares a block-local `my`. Unlike `BlockScope` (which does a full
    /// env+locals save/restore and would revert `:=` bindings the branch makes
    /// to *outer* variables), this only applies the loop bodies' *shadow-only*
    /// restore: a body-local `my $x` that shadows an enclosing same-named
    /// binding is recorded at declaration and the outer value is restored on
    /// exit. Names bound with `:=` to an outer var (not `my`-declared in the
    /// branch) are never recorded, so they survive. Runs the body in
    /// `ip+1 .. body_end`.
    /// `succeed_boundary` says whether *this* block is where a `when`/`default`
    /// succeed signal stops. A bare block or an `if`/`unless`/`else` branch is
    /// such a boundary (`given 5 { if c { when Int {...} }; say "after" }` still
    /// runs the `say`), so the signal is absorbed. A `when`/`default`/`given`
    /// body is NOT: the signal has to reach the enclosing `When`/`Default`/
    /// `Given` op, which turns it into that construct's value.
    BlockLocalScope {
        body_end: u32,
        succeed_boundary: bool,
    },
    /// Succeed barrier around a block body that lexically contains a top-level
    /// `when`/`default`. The succeed a matched `when` raises unwinds only to the
    /// innermost block *containing* the `when` statement, so
    /// `given 5 { if c { when Int { } }; say "after" }` still runs the `say`, and
    /// `given 5 { while ... { when Int { } }; say "after" }` keeps looping. The
    /// op adds no scoping of its own — the body's own `BlockScope` /
    /// `BlockLocalScope` (when there is one) still does that. It runs
    /// `ip+1 .. body_end` and absorbs a succeed signal, resetting the
    /// `when_matched` flag so an enclosing `given` does not break out of its body.
    ///
    /// `has_value`: the block stands where its value is wanted (`do if`), so a
    /// succeed leaves the clause's value on the stack (#23983). Otherwise it
    /// leaves nothing.
    SucceedBarrier { body_end: u32, has_value: bool },
    /// `RECV.protect: { BODY }` with the block's code in place (ADR-15530).
    /// Stack: `[receiver]`. When the receiver is a plain lock, pops it, runs
    /// `ip+1 .. body_end` holding the lock, and continues at `end` with the
    /// block's value on the stack. For anything else it continues at
    /// `body_end`, where the ordinary method call is compiled; the receiver
    /// stays on the stack for it when `keep_receiver` is set.
    ProtectRegion {
        body_end: u32,
        end: u32,
        keep_receiver: bool,
    },
    /// Drop the `state` variables initialized in `ip+1 .. body_end` from the
    /// state store, so their declarations re-run their initializers.
    ///
    /// Raku clones a block every time its ENCLOSING block runs, and a `state`
    /// cell belongs to the clone — so a `state` inside an `if` branch or a bare
    /// nested block restarts on each execution of that construct
    /// (`sub f { if 1 { state $n; say ++$n } }` says `1` on every call). A real
    /// closure gets this from its per-clone `state_scope_id`, and a loop body
    /// from `reset_state_locals_in_range` at loop-statement entry (iterations of
    /// ONE execution share the clone); an inline-compiled `if` branch or bare
    /// block has neither, hence this op at its entry. Emitted only when the body
    /// declares a `state` at its own level — a nested loop/if/block inside it
    /// resets through its own entry.
    ResetStateLocals { body_end: u32 },
    /// Check the top-of-stack value; if falsy, throw X::Phaser::PrePost.
    /// `is_pre` distinguishes PRE (true) from POST (false). `condition_idx` is
    /// the constant index of the condition's source text (e.g. `0`), used for
    /// the exception's `condition` attribute and message; `None` when unknown.
    CheckPhaser {
        is_pre: bool,
        condition_idx: Option<u32>,
    },
    /// Marks the start of an individual LEAVE phaser body within the
    /// KEEP/UNDO queue. `next` points to the start of the next LEAVE
    /// phaser (or the end of the queue). Used by the VM to continue
    /// running remaining LEAVE phasers when one throws an exception.
    LeaveGuard { next: u32 },
    /// Pop the top of the value stack and push it onto the ENTER-result stack.
    /// Emitted at the end of the ENTER section for an ENTER phaser that is the
    /// textually-last statement of its block, so the phaser's entry-time value
    /// can later become the block's result value (Raku semantics: a trailing
    /// `ENTER` phaser provides the block return value).
    PushEnterResult,
    /// Pop the top of the ENTER-result stack and push it onto the value stack.
    /// Emitted at the end of the block body when the block's textually-last
    /// statement is an ENTER phaser, materializing its captured value as the
    /// block result.
    LoadEnterResult,
    /// The value of a statement-form `say`/`put`/`print`/`note` in value position
    /// (a block's or routine's last statement): what the output handle's own
    /// `print` answered when `$*OUT`/`$*ERR` is a user object (Jupyter's `Std.print`
    /// returns `True but role { method __hide }`), else `True`. Stack: `[] → [value]`.
    LoadOutputResult,
    /// A block in value position: `do { ... }`, a block used as a term, and a
    /// `"{...}"` interpolation. Stack: `[] → [value]`.
    ///
    /// The body `[ip+1, body_end)` is compiled inline and leaves exactly one
    /// value; execution resumes at `body_end`. A `leave` signal whose label
    /// matches (or that has none) ends the block with the leave value (an empty
    /// `Slip` by default), and a `succeed` ends it with the succeed value; any
    /// other error propagates. `label` is the block label `leave` matches
    /// against. `scope_routines` snapshots and restores the routine registry,
    /// because the body declares a sub or proto.
    DoBlockExpr {
        body_end: u32,
        label: Option<String>,
        /// Which of the block's own bindings are reverted on exit; see
        /// [`DoBlockIsolation`].
        isolation: DoBlockIsolation,
        /// Constant-pool index of a `Array` of the variable names the block
        /// declares with `my`/`state` in its own scope (sigil-keyed as stored
        /// in env). On an isolating exit those names revert to their pre-block
        /// values (block-local declarations don't leak), while mutations of
        /// OUTER variables persist. `u32::MAX` when there are none / not
        /// isolated.
        isolate_decls_idx: u32,
        /// True when the body declares a routine (`sub`/`proto`) directly in
        /// its own scope. A `do { ... }` block is a block, so such a routine is
        /// lexical to it: the VM snapshots the routine registry on entry and
        /// restores it on exit, exactly as `OpCode::BlockScope` and the
        /// routine-call paths already do. False skips that work entirely, which
        /// is the overwhelmingly common case.
        scope_routines: bool,
    },
    /// `once { ... }`: run the body the first time, and push the remembered
    /// value every time after. Stack: `[] → [value]`.
    ///
    /// The body `[ip+1, body_end)` is compiled inline (`Nil` when it leaves no
    /// value); execution resumes at `body_end`. The value is memoized in the
    /// shared cross-thread `once` store under a key built from this op's ip and
    /// its scope: the method (`m<pkg>::<name>`), the closure clone
    /// (`c<callable id>`) or the once-scope id, so each closure clone runs its
    /// own `once`. An error in the body abandons the claim, so a later execution
    /// runs it again.
    ///
    /// `candidate` tells the candidates of a multi apart, which share the name
    /// the scope is made from ([`CompiledCode::mark_once_sites`]); 0 in code
    /// that is no routine body.
    OnceExpr { body_end: u32, candidate: u64 },
    /// `once { ... }` in a block compiled inline into the chunk around it (a loop
    /// body, a branch, a bare block). The block is cloned each time it is
    /// entered, so its `once` runs again then; the clone lives in this frame, so
    /// the remembered value does too, in local `slot`: `Nil` until the body has
    /// run, a one-element array of the value after. Entering the block clears it
    /// (`reset_state_locals_in_range`). Stack: `[] → [value]`.
    ///
    /// The compiler makes it of an `OnceExpr` when the block around it is done
    /// (`Compiler::scope_once_sites`).
    BlockOnceExpr { body_end: u32, slot: u32 },
    /// A block's `FIRST` phasers, compiled inline as `[ip+1, body_end)` at the
    /// block's entry: they run on the first call of each closure clone and are
    /// skipped ever after (rakudo's `p6takefirstflag`). The flag is the one a
    /// `.map`/`.grep` loop takes for the same clone
    /// (`Interpreter::take_closure_first_flag`), keyed by the running clone's
    /// state scope. Stack: unchanged (#17945).
    FirstPhaser { body_end: u32 },
    /// A `BEGIN <expr>` whose value the phaser lifter could not hoist out of its
    /// enclosing routine (module bodies are not lifted at all — see
    /// `compile_expr_phaser`). The body still runs at most once: the result is
    /// memoized in the `once` store under a compile-time site id, so unlike
    /// `OnceExpr` the memo is shared by every clone of the enclosing code object,
    /// which is what BEGIN means (one value, baked in at compile time).
    BeginOnceExpr { body_end: u32, site_id: u64 },
    /// `given` in value position (`do given X { ... }`, and the `with`/
    /// `without`/`given` statement-modifier desugars). Stack: `[topic] → [value]`.
    ///
    /// The value-position twin of [`Self::Given`]: pops the topic, binds it as
    /// `$_` for the body `[ip+1, body_end)`, and pushes the body's last value or
    /// the value a matching `when`/`default` succeeded with (`Nil` otherwise).
    /// `$_` and the topic-source bookkeeping are restored afterwards, and a topic
    /// that is an element (`given @a[i]`) has its final value written back.
    ///
    /// `restore_outer_topic` mirrors [`Self::Given`]'s flag: a pointy body
    /// (`do given X -> $p`) leaves the enclosing `$_` visible once its
    /// synthetic declaration has read the topic.
    DoGivenExpr {
        body_end: u32,
        restore_outer_topic: bool,
        /// As [`Self::Given`]'s `topic_slot` (ADR-19613).
        topic_slot: Option<u32>,
        /// As [`Self::Given`]'s `pointy_rw`.
        pointy_rw: bool,
    },
    /// Create a lazy gather list from `stmt_pool[.0]`. `.1` indexes the
    /// analysis-only escaping closure compiled from the same body
    /// (`surface_stashed_body_free_vars`): exec boxes the captured-and-mutated
    /// lexicals it names (`box_captured_lexicals`) BEFORE snapshotting the env,
    /// so a lazy pull after the frame moves on reads the live cell, not a stale
    /// by-value copy. `.2` is what the gather becomes (ADR-11678 §2.3).
    MakeGather(u32, Option<u32>, GatherMode),
    /// Force eager evaluation of the top-of-stack value (LazyList → Array)
    Eager,
    /// `callable(args) = value`, the `crate::lvalue_call::ASSIGN_CALLABLE`
    /// write with call arguments. Stack: `[callable, args, value] → [result]`,
    /// `args` one array of the call arguments.
    ///
    /// An object called through its `CALL-ME` is called the way
    /// [`Self::CallOnValue`] calls it, and the value is assigned into the
    /// container it hands back (an `is rw` attribute, a `Proxy`). Every other
    /// callable keeps the routine-lvalue rules of
    /// `Interpreter::assign_callable_lvalue_with_values`.
    AssignCallOnValue,
    /// Call a computed callee: `$f(1)`, `$f.(1)`, `{ ... }(7)`, `%h<k>()`.
    /// Stack: `[callee, a1, …, an] → [result]` (`n` = `arity`).
    ///
    /// A `HashEntryRef` callee is resolved and a weak Sub upgraded (a dead one
    /// calls as `Nil`), then `vm_call_on_value` makes the call and an `is rw`
    /// argument is written back. The op records its resume point, so
    /// `CONTROL { .resume }` works for a call like `my $w = &warn; $w("x")`.
    CallOnValue {
        arity: u32,
        arg_sources_idx: Option<u32>,
        /// Every positional argument at this call site is a syntactically
        /// container-less expression (a literal, or an operator result built
        /// only out of such) — see
        /// `crate::compiler::Compiler::expr_yields_container_less_value`.
        /// A bare block invoked this way binds its implicit `$_` to a value
        /// with no container, so `{ $_ = 5 }(7)` is `X::AdHoc` "Cannot assign
        /// to an immutable value" in raku while `{ $_ = 5 }($v)` writes
        /// through. Carried to the block as `TopicArgSite::bare`.
        bare_args: bool,
    },
    /// Call a code variable by name, `&name(args)`. Stack: `[a1, …, an] →
    /// [result]`; there is no callee on the stack.
    ///
    /// `name_idx` is the constant-pool index of the name WITHOUT the `&`
    /// (`foo`, `!attr`, `Pkg::f`). The callee is resolved through
    /// `resolve_code_var`, the frame's `&name` slot, a module-scope lexical, and
    /// a `!attr` on `self`; when all of those are empty the name is called as a
    /// sub (native function, then compiled function, then the by-name call).
    CallOnCodeVar {
        name_idx: u32,
        arity: u32,
        arg_sources_idx: Option<u32>,
        /// See [`OpCode::CallOnValue`]'s `bare_args`.
        bare_args: bool,
        /// For a closure's read-only free `&name` -- an enclosing routine's
        /// `&`-parameter or `my &name` -- the index of its upvalue
        /// (`CompiledCode::compute_upvalues`). The callee is then the captured
        /// binding itself, read by index instead of by name through the
        /// running frame's env (ADR-12529 §2.1). `None` for every other name,
        /// and the by-name resolution above stays the fallback when the
        /// upvalue array holds no entry for it.
        upvalue: Option<u32>,
        /// The running frame's own `&name` slot in scope at the call (a
        /// `&`-sigil parameter such as `:&cmp`, or a `my &name`), resolved as
        /// `GetCodeVarLocal` resolves `&name` as a value. The callee is that
        /// slot's binding, read by index instead of through the by-name env
        /// walk; an unset slot falls back to the by-name resolution.
        local_slot: Option<u32>,
        /// What a call written as `name(...)` knows of its arguments, as
        /// `CallFunc`'s: the name is a declared routine the call reaches
        /// through its binding. `NONE` for a written `&name(...)`.
        static_arg_types: StaticArgTypes,
    },
    /// Third field: true when this is a bare block `{ }`, false for `sub { }`.
    MakeAnonSub(u32, Option<u32>, bool),
    /// Third field: true when generated by Whatever-currying (WhateverCode).
    /// Last field: the declarator a `method (...) { }` / `submethod` literal was
    /// written with, which decides the type the closure reports (`Sub` otherwise).
    MakeAnonSubParams(
        u32,
        Option<u32>,
        bool,
        Option<Symbol>,
        crate::ast::RoutineDeclarator,
    ),
    /// Third field: true when generated by Whatever-currying (WhateverCode).
    MakeLambda(u32, Option<u32>, bool),
    /// Build a bare-block closure. Stack: `[] → [Sub]`.
    ///
    /// `.0` indexes `CompiledCode::stmt_pool` (a `Stmt::Block`) and `.1`
    /// `closure_compiled_codes` (its precompiled body). The Sub is marked as a
    /// bare block with no parameters, and captures its environment:
    /// captured-and-mutated lexicals are boxed into shared cells first, then the
    /// upvalues are taken. Emitted by `compile_expr_block` for an `Expr::Block`
    /// whose body uses placeholders; a placeholder-free block is inlined, and a
    /// source `{ $^a + $^b }` term compiles to [`Self::MakeAnonSubParams`], so
    /// this op is rarely reached from source.
    MakeBlockClosure(u32, Option<u32>),
    // -- Indexing --
    /// `is_positional` is true when the subscript was `[...]` (positional),
    /// false when `{...}` or `<...>` (associative).
    Index { is_positional: bool },
    /// `GetUpvalue { index, name_idx }` fused with the positional
    /// [`Self::Index`] that consumes it, for an index computed by pure stack
    /// ops (`CompiledCode::fuse_upvalue_index_reads`). Stack: `[index] → [elem]`.
    ///
    /// A captured array shared between threads is then read from its cell's
    /// published snapshot without cloning the node or taking a lock
    /// (ADR-18637); anything else reads the upvalue and indexes it exactly as
    /// the unfused pair does.
    IndexUpvalue { index: u32, name_idx: u32 },
    /// `GetUpvalue { index, name_idx }` fused with the associative
    /// [`Self::Index`] that consumes it, `%var{$key}` for a key computed by
    /// pure stack ops: the hash twin of [`Self::IndexUpvalue`]. Stack:
    /// `[key] → [value]`.
    ///
    /// A present `Str`/`Int` key of a captured hash shared between threads is
    /// then read from its cell's published snapshot (ADR-18637 for hashes,
    /// #19975); anything else reads the upvalue and indexes it exactly as the
    /// unfused pair does.
    KeyUpvalue { index: u32, name_idx: u32 },
    /// [`Self::KeyUpvalue`] whose key is one local read or one constant,
    /// `%var{$k}` / `%var<k>`, fused in too: the op reads the key where it
    /// lives instead of having it pushed. Stack: `[] → [value]`.
    ///
    /// A pushed `Str` key is a clone, and a clone of a constant's (or of a
    /// local holding a constant's) string bumps one reference count that every
    /// thread running the same code shares, so threads reading one captured
    /// hash serialized on that count's cache line (#21212). Reading the key in
    /// place leaves it untouched. Whenever the key is not read in place the op
    /// pushes it exactly as the skipped `GetLocal` / `LoadConst` would and
    /// continues as `KeyUpvalue`.
    KeyUpvalueAt {
        index: u32,
        name_idx: u32,
        key: UpvalueKey,
    },
    /// Preserve an existing scalar cell in a List when indexing for `.VAR`.
    /// Other subscripts use the ordinary Index semantics.
    IndexVarRef { is_positional: bool },
    /// Emitted between a bareword target and its positional subscript op.
    /// Stack: `[target, index]`. When the target is a type object the
    /// subscript parameterizes it (`Array[Int]`), which a subscript of any
    /// other expression never does: the operands become `[(type,), 0]`, so
    /// the op that follows reads the type. Any other target (a sigilless
    /// list, a constant, a sub's result) keeps its operands.
    ///
    /// `grouped`: the bracket holds one item, a parenthesized list
    /// (`R[(1, 2)]`) or a scalar variable (`R[$list]`), which is ONE type
    /// argument of a role, as a call's `f((1, 2))` is one argument.
    ///
    /// `name_idx`: the constant that holds the bareword, which may turn out to
    /// name a sub (`sub f { Int }; f[0]`): its result is subscripted as any
    /// other value. `None` for a type the parser read as a literal.
    TypeNameSubscript {
        grouped: bool,
        name_idx: Option<u32>,
    },
    /// [`OpCode::Index`] emitted as the *receiver* of a method call
    /// (`@a[0].mut`, `%h<a>.mut`) — ADR-0067's subscript-receiver producer.
    ///
    /// A raw invocant parameter binds the caller's container, but a subscript
    /// receiver has no name for slice 3b's arrival gate to box and `Index` has
    /// already read the element's *value* onto the stack by the time
    /// `CallMethod` runs. This variant hands over the element's own `Scalar`
    /// cell instead, which `CallMethod`'s existing decontainerize chokepoint
    /// makes invisible to every callee that does not bind its invocant raw.
    ///
    /// Rawness is not statically known (it depends on the element's runtime
    /// type), so the compiler emits this unconditionally for every
    /// `<subscript>.method(...)`. The runtime gate is the same set-only
    /// process-global mirror slice 3b uses: a program that declares no
    /// raw-invocant method anywhere pays one relaxed atomic load and then runs
    /// `Index` verbatim.
    ///
    /// `vivify` is set when the method name is statically one that
    /// autovivifies an undefined receiver (`push`, `ASSIGN-KEY`, ...; or the name
    /// is only known at run time): the producer then also hands out a missing
    /// element's deferred location, with no raw-invocant callee needed, and
    /// `CallMethod` stores the fresh container into it (ADR-13823).
    ///
    /// `slice_cells` is set when the method is one that hands the receiver's
    /// elements to the caller or to a callback (`map`, `grep`, `first`, `kv`,
    /// ...): a slice receiver (`@a[0..1].map({ $_ = 6 })`) is then the `List`
    /// of the selected elements' own cells, as Rakudo's slice is a `List` of
    /// the Array's Scalars, so a write through `$_` reaches the Array (#17401).
    /// A slipped slice argument (`f(|@a[0,])`) uses the same producer to pass
    /// those cells to `is rw` parameters after `MakeSlip` spreads them.
    ///
    /// `cell` is set when the method replaces its receiver's value
    /// (`subst-mutate`, `method_table::writes_receiver_value`): an existing
    /// element is then handed out as its cell with no raw-invocant callee
    /// needed, so the row stores the new value through it.
    IndexInvocantRef {
        is_positional: bool,
        vivify: bool,
        slice_cells: bool,
        cell: bool,
    },
    /// ADR-0067's subscript-ARGUMENT producer: the twin of
    /// [`Self::IndexInvocantRef`] one position over. `$b(@a[0])`,
    /// `$obj.m(@a[0])` and `&g(@a[0])` must hand the element's own container to
    /// a callee that binds that argument to the caller's location — an
    /// `is rw`/`is raw`/sigil-less parameter, or a bare block's implicit `$_`.
    ///
    /// The named-callee spelling `g(@a[0])` uses it too
    /// ([`RwArgCallee::Named`], ADR-0059 Slice 3): it retired the
    /// copy-in/copy-out `__mutsu_index_rw_arg_*` temps `CallFunc` used to
    /// carry. A plain `Index` has already read the element's *value* by the
    /// time the call op runs, so without this producer there is nothing left
    /// to write back to.
    ///
    /// A subscript past the end of an array, or a missing hash key, produces
    /// the deferred vivification token (`HashEntryRef`) rather than growing
    /// the container: a `\x` parameter that only reads leaves the container
    /// untouched, and the first write through the parameter creates the
    /// element, as in rakudo.
    ///
    /// Gated at run time on the real callee, exactly as
    /// [`Self::MarkRwArgRefContextCallee`] is — a signature is not knowable at
    /// compile time, and promoting an element slot is a real mutation of the
    /// container's storage, so the producer must not fire for an ordinary
    /// argument. `RwArgCalleeMark::stack_offset` counts the argument values
    /// already above the callee; this op runs with the subscript's own target
    /// and index still on the stack, so the callee sits one slot deeper than it
    /// does for the accessor marker.
    IndexArgRef(Box<IndexArgRefMark>),
    /// [`Self::IndexArgRef`]'s gate on its own, for an argument whose location
    /// one op cannot produce: a *nested* subscript passed to a named routine
    /// (`g(%h<a><b>)`, ADR-0059 Slice 3). Pushes whether the callee binds that
    /// positional to the caller's container, and the compiler branches to a
    /// container-mode compile of the argument or an ordinary read. Only
    /// emitted with [`RwArgCallee::Named`], which reads nothing off the stack.
    /// Stack: `[] -> [Bool]`.
    RwArgCalleeBindsContainer(Box<RwArgCalleeMark>),
    /// Auto-vivifying index that does NOT create the hash entry if missing.
    /// Returns a HashEntryRef that defers creation until write.
    /// Used for the outermost level of `:=` bind so that binding alone
    /// does not autovivify (e.g. `my $b := %h<a><b>` keeps %h empty).
    ///
    /// `is_positional` mirrors [`OpCode::Index`]: true for `[...]`, false for
    /// `{...}` / `<...>`. It is what the deferred token's path step records, so
    /// a positional step over a not-yet-existent container walk-creates an
    /// `Array` rather than a `Hash` keyed by the stringified index.
    IndexAutovivifyLazy { is_positional: bool },
    /// Like IndexAutovivifyLazy, but the index is the TERMINAL element of a `:=`
    /// bind RHS. A container-valued (Array/Hash) leaf is promoted to a
    /// `ContainerRef` cell — not kept as a traversal back-reference.
    ///
    /// `raw_list_elem` marks this terminal subscript as one whose CONSUMER
    /// settles its own writability from the element it receives, so an
    /// immutable `List`'s scalar leaf must be handed back raw rather than
    /// promoted to a private cell. Two shapes qualify:
    ///
    /// - a `:=` DECLARATION — `my \a := (5, 6)[0]` (including each sigilless
    ///   target of a list-destructuring bind) and `my $x := (5, 6)[0]`. Such a
    ///   name is bound to whatever the element denotes, so rakudo settles its
    ///   mutability from the bound thing: an `Array` element is a container and
    ///   writes through, while a `List` element is a plain value and a later
    ///   `a = 10` / `$x = 10` dies.
    /// - a `return-rw` OPERAND — `sub g(\c) is rw { return-rw c[0] }`. The
    ///   caller's `g(...) = 9` writes through whatever came back, and for a
    ///   `List` element rakudo refuses with "Cannot modify an immutable
    ///   Int (1)". `Crane::In`'s `Positional:D` descent is this shape, and the
    ///   promotion made `Crane.set` on an immutable `List` silently succeed.
    ///
    /// In both cases an element that already IS a container (a captured source
    /// cell from `($x, $y)`, a `take-rw` cell, a nested `Array`/`Hash`) is
    /// handed back unchanged and stays writable.
    ///
    /// The flag is deliberately NOT set for a loop-parameter bind. The same
    /// over-promotion also makes a `List`-element loop parameter wrongly
    /// writable, but suppressing it there breaks consumers that lean on the
    /// promotion (a chunked `for @flat -> \a, \b` binding, `.kv` on a mutable
    /// QuantHash or a `Pair`); see
    /// `news/2026-09/immutable-element-store-and-bind.md`.
    IndexAutovivifyLazyTerminal {
        is_positional: bool,
        raw_list_elem: bool,
    },
    /// The tail subscript of a `.map` block (#16919): hand back the element's
    /// own container the way [`Self::IndexAutovivifyLazyTerminal`] does, but only
    /// for a receiver that HAS element containers (an `Array`, a `Hash`, a
    /// `Stash`); any other receiver (a `CArray` handle, a `Buf`, an `Instance`
    /// with its own `AT-POS`) is read as an ordinary `Index`, so a native view
    /// is not captured as a deferred reference. A missing entry is read too,
    /// since nothing exists to bind. Stack: `[target, index] -> [element]`.
    IndexTailElem { is_positional: bool },
    /// `%h<k>:delete` / `@a[i]:delete`. First field is the container variable's
    /// name (const-pool index); the optional second is its compile-time-resolved
    /// local slot (§1.5: the mutated container is written back through this exact
    /// slot instead of a by-name `code.locals` search — docs/lexical-scope-slot-
    /// campaign.md). `None` for a non-local / EVAL-carrier container.
    ///
    /// The third field is the bracket the subscript was written with, for the user
    /// `postcircumfix` candidate that takes `:delete` (#14538).
    DeleteIndexNamed(u32, Option<u32>, SubscriptKind),
    /// Delete from a computed container, `[target, index] → [deleted]`.
    ///
    /// Only emitted for the `:exists:delete` combination on a container that is
    /// not a named variable (`(expr)<k>:exists:delete`); the target and index are
    /// compiled a second time for it, after `ExistsIndexAdv` has produced the
    /// exists result, and the deleted value is then popped. The index may be a
    /// single key or index, a Whatever, an Array or a Range. An immutable `Map`
    /// refuses. Named containers use [`Self::DeleteIndexNamed`].
    ///
    /// The field is the bracket the subscript was written with (see
    /// [`Self::DeleteIndexNamed`]).
    DeleteIndexExpr(SubscriptKind),
    /// Multi-dimensional indexing: @a[$x;$y;$z]
    /// Stack: `[target, dim0, dim1, ..., dimN] → [result]`
    ///
    /// `is_positional` records the bracket kind — see `MultiDimIndexAssign`.
    /// An associative multi-dim read is a slice even when every dimension is a
    /// single key, so it hands back a `List` (`%h{1;2}` is `(5,)`).
    MultiDimIndex { ndims: u32, is_positional: bool },
    /// Multi-dimensional index assignment: @a[$x;$y;$z] = value
    /// Stack: [value, dim0, dim1, ..., dimN] (target by name)
    ///
    /// `is_positional` records the subscript's bracket kind: `[...]` walks a
    /// (possibly shaped) Positional, while `{...}` / `<...>` walks a chain of
    /// nested Hash keys — an Associative has no shape, so each level
    /// autovivifies a Hash and stringifies its key.
    MultiDimIndexAssign {
        name_idx: u32,
        ndims: u32,
        is_positional: bool,
    },
    /// Multi-dimensional index assignment whose target is a subscript CHAIN
    /// rooted at a named variable: `%o<inner>{1;2} = 5`, `@a[0]{1;2} = 5`.
    /// Stack: [value, prefix0, ..., prefixP-1, dim0, ..., dimN-1]
    ///
    /// The chain prefix is walked (autovivifying each missing level with the
    /// bracket kind of the subscript that follows it) against the *resolved*
    /// root variable, so the assignment lands in the real container instead of
    /// the detached value `MultiDimIndexAssignGeneric` would have popped.
    /// `prefix_flags_idx` names a constant Array of Bool: the `is_positional`
    /// flag of each prefix subscript, innermost first.
    MultiDimIndexAssignNested {
        name_idx: u32,
        prefix_depth: u32,
        prefix_flags_idx: u32,
        ndims: u32,
        is_positional: bool,
    },
    /// Multi-dimensional index assignment (generic target)
    /// Stack: [target, dim0, ..., dimN, value]
    MultiDimIndexAssignGeneric { ndims: u32, is_positional: bool },
    /// Multi-dimensional index as an lvalue (`:=` bind RHS, or a raw `\target` /
    /// `is rw` argument). Descends the nested array/hash through all (scalar)
    /// dimensions, promoting the leaf to a shared `ContainerRef` cell so a later
    /// assignment writes through to the real container. Slice dimensions and
    /// associative multi-dimensional subscripts retain a list of leaf cells.
    /// Stack: [target, dim0, ..., dimN] → [ContainerRef | List | value]
    MultiDimIndexBindRef { ndims: u32, is_positional: bool },
    /// Turn the element a `for @a[0] { }` / `for %h{$k} { }` subscript read
    /// into the list the loop iterates: an element's container, a deferred
    /// element token or an itemized value is ONE item, a slice or a bare list
    /// stays the list it is. The operand is the constant holding the source's
    /// name for an "uninitialized value" warning, read by the compiler only.
    /// Stack: `[v] → [list]`
    ForElementSource(Option<u32>),
    /// The list a writing loop over `$b.list` / `@$b` / `$b[]` iterates when
    /// `$b` holds a `Buf`: references to its elements in place of their values.
    /// Any other source keeps the list that was read.
    /// Stack: `[list, source] → [list]`
    ForBufElements,
    /// What a scalar, an element or an accessor answers, read for the
    /// containers of the elements it holds: references to the elements of a
    /// `Buf`, the element cells of an Array as `HeldCells` says. Any other
    /// value stays itself.
    /// Stack: `[v] → [list | v]`
    HeldCells(HeldCells),
    /// Hash hyperslice: recursively iterate hash with given adverb mode.
    /// Stack: `[target] → [result list]`
    HyperSlice(u8),

    // -- String interpolation --
    /// Join the parts of an interpolating string, `"a $x b"` /
    /// `"{expr}"`. Stack: `[p1, …, pn] → [Str]`.
    ///
    /// The operand is `n`, the number of parts on the stack (first part
    /// deepest), not a pool index. The compiler pushes each literal chunk
    /// and interpolated value in order; an `@a` part is compiled as
    /// `join(" ", @a)` and a `%h` part as `~%h`. A single part that is
    /// already a `Str` is left in place untouched.
    ///
    /// Each part is stringified here: a `Proxy` is FETCHed and a container
    /// read through, a deferred `.map` Seq is run, `Nil` warns and counts as
    /// `""`, a `Regex` warns and counts as `""`, an unhandled `Failure`
    /// throws, and a non-`utf8` Blob dies (`X::Buf::AsStr`). An instance
    /// (or a type object) with a user method goes through `.Stringy` /
    /// `.Str` method dispatch, and a write that method makes to a caller's
    /// lexical is reconciled afterwards.
    StringConcat(u32),

    // -- Loop control --
    /// `last` / `last LABEL`: leave the innermost (or the labelled) loop.
    /// Stack: `[] → []`; the op never falls through.
    ///
    /// Raises a `last` control signal carrying the label (`None` for the
    /// innermost loop), which the loop opcodes ([`Self::RepeatLoop`],
    /// [`Self::WhileLoop`], [`Self::CStyleLoop`], [`Self::ForLoop`], ...)
    /// catch when the label matches. With no loop construct anywhere in the
    /// dynamic extent it raises `X::ControlFlow::Illegal` instead of an
    /// uncatchable signal. Emitted for the `last` statement and the `last`
    /// term.
    Last(Option<String>),
    /// `next` / `next LABEL`: end the current iteration and continue with
    /// the next one (the loop's condition / step still runs). Stack:
    /// `[] → []`; never falls through. Same label and
    /// `X::ControlFlow::Illegal` rules as [`Self::Last`].
    Next(Option<String>),
    /// `redo` / `redo LABEL`: restart the current iteration's body without
    /// re-testing the condition or advancing the iterator. Stack: `[] → []`;
    /// never falls through. Same label and `X::ControlFlow::Illegal` rules
    /// as [`Self::Last`].
    Redo(Option<String>),
    /// v6.e `last VALUE`: pop `VALUE` and raise the `last` signal carrying it
    /// as the iteration's contribution to the loop's result (`return_value`).
    /// A `Label` value is instead the labelled `last` (`last(FOO)`). Stack:
    /// `[value] → []`; never falls through. Same `X::ControlFlow::Illegal`
    /// rule as [`Self::Last`].
    LastValue,
    /// v6.e `next VALUE`: as [`Self::LastValue`], for `next`.
    NextValue,
    /// The `Label` check of a valued `last` (`true`) / `next` (`false`) in a
    /// gather-lowered loop, before its value is taken: a `Label` on top of
    /// the stack is popped and raises the labelled signal; any other value is
    /// left in place. Stack: `[value] → [value]`.
    LoopControlLabelArg(bool),

    // -- Given/When control --
    /// `proceed`: leave the current `when`/`default` body and continue with
    /// the statement after it, as if the clause had not matched. Stack:
    /// `[] → []`; never falls through.
    ///
    /// Raises the proceed control signal, which [`Self::When`] and
    /// [`Self::Default`] consume (a postfix `STMT when COND` does not: it
    /// lets the signal unwind to the nearest real `when` clause). Emitted
    /// for the `proceed` statement.
    Proceed,
    /// `succeed`: leave the innermost `given`/topicalizing block as if the
    /// current `when` clause had matched and completed. Stack: `[] → []`;
    /// never falls through.
    ///
    /// Raises the succeed control signal with no value (`Nil`), which
    /// [`Self::Given`] (or a `for` loop iteration) catches. Emitted for the
    /// `succeed` statement; a matching `when`/`default` body raises the same
    /// signal itself, carrying the body's value.
    Succeed,
    /// `done` — terminate the innermost react event loop
    ReactDone,
    /// The `supply { ... }` desugar's own `done` terminator (see
    /// `ast::Stmt::SupplyBodyDone`) — ends just the current closure's
    /// synchronous execution, distinct from both `Return` and `ReactDone`.
    SupplyBodyDone,
    /// Tag the current value as coming from a named container (for Scalar binding).
    /// The second field is the compile-time-resolved local slot for the source
    /// name (§1.5 slot baking; `None` = non-local): with shadow slots active the
    /// container writeback targets `locals[slot]` instead of the ambiguous
    /// by-name (`position`) resolution.
    TagContainerRef(u32, Option<u32>),
    /// Tag the current value as coming from a reversed named container (for
    /// `@a.reverse` writeback); same slot-baking contract as `TagContainerRef`.
    TagContainerRefReversed(u32, Option<u32>),
    /// Drop the pending topic-source tag: the branch of a choice topic
    /// (`given $a // 2`) that picked a value rather than a variable, so the
    /// `given` neither aliases nor writes back to an earlier tag (#20102).
    ClearContainerRefTag,
    /// Topicalize a container *element* (`given %h<k>` / `given @a[i]`) as an
    /// lvalue: pop the index and then the container value from the stack, read
    /// element `container[index]`,
    /// push it as the topic value, and record the (container, index) source so
    /// the `given`/`with` body's final `$_` (after `$_ = ...` or `.push`) is
    /// written back to that element. `positional` is true for `@a[i]`, false for
    /// `%h<k>`. The operand is the constant index of the container variable name.
    /// `observed`: the body can tell the element's container from a copy of its
    /// value, so `$_` is that container.
    TagElementSource {
        container_idx: u32,
        positional: bool,
        observed: bool,
    },
    /// Variant of `TagElementSource` for a chained lvalue such as
    /// `with %h<a><b>`. The root container's value and then the compiled
    /// indices are on the stack in source order; the VM reads the final value and records the whole path so the
    /// topicalizing `given` can write back to the leaf.
    TagElementSourcePath {
        container_idx: u32,
        positionals: Vec<bool>,
        observed: bool,
    },
    /// Clear a pending `TagElementSource` when a `with`/`without` condition
    /// takes its false branch without entering the topicalizing `given`.
    ClearElementSource,

    /// Clear an aggregate variable (@/%) in-place so references see the change.
    UndefineAggregate(u32),

    // -- Unary coercion --
    /// Prefix `+` (numeric coercion). Stack: `[v] → [Numeric]`.
    ///
    /// A `Proxy` is FETCHed first, and a Junction is threaded element by
    /// element. A list, array or `Seq` numifies to its element count (a
    /// deferred `.map` is run first; a lazy list yields an `X::Cannot::Lazy`
    /// Failure); a `Range` to its element count; a `Str` is parsed as a Raku
    /// number (`X::Str::Numeric` Failure when it is not one); an instance
    /// dispatches its `Numeric` method (a role's, for a punned mixin). A type
    /// object warns and yields its numeric zero (`+Int` is `0`), except `Mu`,
    /// which is an error.
    NumCoerce,
    /// Prefix `~` (string coercion). Stack: `[v] → [Str]`.
    ///
    /// A `Proxy` is FETCHed and a `ContainerRef` is read through first; a
    /// deferred `.map` Seq is run. An instance dispatches its user `Str`
    /// method; lists stringify element by element, space-separated. `~Nil`
    /// and `~/regex/` warn and yield `""`, `~Mu` is an error, and an
    /// unhandled `Failure` throws. Also emitted for the `~~=` assignment.
    StrCoerce,
    /// Prefix `^` (the up-to range). Stack: `[n] → [Range]`: `0 ..^ n`.
    ///
    /// A non-numeric operand is numified first (so `^@a` ranges over the
    /// indices of `@a`). An `Int` gives the integer range; a `Num`, `Rat` or
    /// big integer gives a range with that end point; anything that is not
    /// numeric at all gives the empty range `0..^0`.
    UptoRange,

    /// METAOP_ASSIGN identity substitution for the LHS of `$x OP= $y`: replace a
    /// top-of-stack type object with the operator's zero-argument value (`0` for
    /// `+`/`-`, `1` for `*`/`**`), or throw for the operators that have none
    /// (`/`, `%`). A no-op for a concrete value. This is what keeps the bare
    /// arithmetic infixes free to reject an uninitialized operand outright.
    MetaAssignIdentity(crate::token_kind::MetaAssignIdentity),

    // -- Prefix increment/decrement (returns NEW value) --
    /// Prefix `++$x` on a named scalar. Stack: `[] → [new value]`.
    ///
    /// The first operand is the constant-pool index of the variable name;
    /// the second is its compile-time-resolved local slot (§1.5,
    /// `docs/archive/lexical-scope-slot-campaign.md`), or `None` for a non-local
    /// target (global, `our`, dynamic, a temp value), which is stepped in
    /// `env` by name.
    ///
    /// The variable is read, stepped with `.succ` semantics
    /// (`crate::builtins::value_succ`: `Int`, magic string increment
    /// `"a9"` → `"b0"`, a user `succ` method on an instance), type-checked
    /// against its declared constraint, and written back through whatever
    /// holds it (a local slot, a shared `ContainerRef` cell, a `Proxy`, an
    /// attribute cell, `$CALLER::x`), with the new value carried along the
    /// sigilless alias chain. An undefined variable counts from `0`. A
    /// read-only operand raises `X::Multi::NoMatch` naming `prefix:<++>`.
    /// All four scalar `++`/`--` ops share one body, `exec_scalar_incdec_op`
    /// (#9450).
    PreIncrement(u32, Option<u32>),
    /// Prefix `--$x` on a named scalar. Stack: `[] → [new value]`. As
    /// [`Self::PreIncrement`], stepping with `.pred` semantics
    /// (`crate::builtins::value_pred`).
    PreDecrement(u32, Option<u32>),
    /// Prefix `++` on a subscripted element, `++@a[$i]` / `++%h<k>`. Stack:
    /// `[index] → [new value]`.
    ///
    /// The first operand is the constant-pool index of the container
    /// variable's name; the second is the *base container's* local slot
    /// (see [`Self::PostIncrementIndex`] for why it is needed), or `None`.
    /// The element is autovivified when missing (a typed array fills with
    /// its element type), stepped, and written back; `@!attr` elements reach
    /// the attribute's cell. The indexed forms share `exec_inc_dec_index_op`.
    /// The third operand is whether the subscript is positional (`[ ]`),
    /// which decides what an undefined base autovivifies into
    /// (`my $x; $x<a>++` makes a Hash, `$x[0]++` an Array).
    PreIncrementIndex(u32, Option<u32>, bool),
    /// Prefix `--` on a subscripted element, `--@a[$i]` / `--%h<k>`. Stack:
    /// `[index] → [new value]`. As [`Self::PreIncrementIndex`].
    PreDecrementIndex(u32, Option<u32>, bool),

    // -- Variable access --
    /// Read a named capture, `$<name>`. Stack: `[] → [value]`.
    ///
    /// The operand is the constant-pool index of the key wrapped in angle
    /// brackets (`<name>`). The value is taken from an `env` binding of that key,
    /// else from `$/` (a Hash is indexed, any other Match gets `AT-KEY`), else
    /// `Nil`. A multi-key `$<a b>` emits one op per key followed by
    /// [`Self::MakeArray`]. Positional captures (`$0`) are plain
    /// [`Self::GetGlobal`] reads.
    GetCaptureVar(u32),
    /// Read a code variable, `&foo` (including `&?ROUTINE`, `&?BLOCK`,
    /// `&!attr` and `&Pkg::f`). Stack: `[] → [Code]`.
    ///
    /// The operand is the constant-pool index of the name WITHOUT the `&`. It
    /// resolves through the frame's `&name` slot, the frame's lexical routines,
    /// the runtime `resolve_code_var`, a module-scope lexical, the block stack
    /// (`?BLOCK`) and `self`'s attribute (`!attr`). An unresolved name is `Nil`,
    /// the `Any` type object when it is `::`-qualified, and
    /// `X::Undeclared::Symbols` inside an `EVAL`.
    GetCodeVar(u32),
    /// [`Self::GetCodeVar`] for a `&name` the compiler resolved to a local
    /// slot of this frame. Stack: `[] → [Code]`.
    ///
    /// A frame can hold several slots named `&name` -- an inner block's `my
    /// &f`, or a nested `if EXPR -> &f` -- and only the compiler's scoped
    /// `local_map` knows which one a read names; a run-time by-name probe
    /// always found the first, so the inner read saw the OUTER binding. The
    /// slot is read first; when it is still `Nil` the read resolves exactly
    /// as `GetCodeVar(name_idx)` does, minus the by-name slot probe.
    GetCodeVarLocal { name_idx: u32, slot: u32 },

    // -- Postfix operators --
    // The optional second field is the compile-time-resolved local slot for the
    // named scalar (§1.5: bakes the scope-correct slot so the RMW writeback
    // mirrors the exact slot instead of a by-name `code.locals` search, which is
    // ambiguous once a name occupies several slots — docs/lexical-scope-slot-
    // campaign.md). `None` for a non-local (global / `our` / dynamic / a temp
    // value target), where the writeback stays env-by-name.
    /// Postfix `$x++` on a named scalar. Stack: `[] → [old value]`.
    ///
    /// Operands and semantics as [`Self::PreIncrement`], except that the
    /// expression's value is the value *before* the step. An undefined
    /// variable is normalized to `0` first, so `my $x; $x++` yields `0`.
    PostIncrement(u32, Option<u32>),
    /// Postfix `$x--` on a named scalar. Stack: `[] → [old value]`. As
    /// [`Self::PostIncrement`], stepping with `.pred` semantics.
    PostDecrement(u32, Option<u32>),
    /// `$c[i]++` / `%h<k>--`. The optional second field is the same §1.5
    /// compile-time-resolved local slot as `PostIncrement`'s: the *base
    /// container's* slot. Without it the VM located the container by name, which
    /// picks the FIRST `code.locals` entry with that name — so an inner
    /// `my $b = [0, 3]` shadowing an outer `my $b` inside the same frame
    /// (a bare block, which shares the enclosing frame's locals) incremented the
    /// OUTER array's element.
    /// The third field is the subscript's positional flag, as
    /// [`Self::PreIncrementIndex`]'s.
    PostIncrementIndex(u32, Option<u32>, bool),
    /// Postfix `--` on a subscripted element, `@a[$i]--` / `%h<k>--`. Stack:
    /// `[index] → [old value]`. Operands as [`Self::PostIncrementIndex`];
    /// shares `exec_inc_dec_index_op` with the other indexed forms.
    PostDecrementIndex(u32, Option<u32>, bool),
    /// Named index assignment: `var[idx] = value` where `var` is a variable
    /// the compiler did not resolve to a local slot (a free variable, a
    /// global, a dynamic, an attribute; a slot-resolved target compiles to
    /// [`Self::IndexAssignLocal`]). `is_positional` records whether the
    /// subscript was `[...]` (positional) or `{...}`/`<...>` (associative);
    /// used to choose Array vs Hash when autovivifying a missing variable.
    IndexAssignExprNamed {
        name_idx: u32,
        is_positional: bool,
        /// Whether the compiler evaluated the subscript before the RHS. Raku
        /// evaluates an lvalue's target and index before its assigned value;
        /// the legacy stack layout remains available for the other emitters.
        index_first: bool,
        /// `%h{$k} ~= rhs` / `@a[$i] ~= rhs` fused with its `Concat` (#9141).
        /// The stack is `[index, element, rhs]` instead of `[index, value]`,
        /// and the op concatenates before storing. The fusion exists for
        /// ownership: an unfused `Concat` sees the element held twice (the
        /// container and the stack) and must copy the whole accumulated
        /// string, O(len) per append; the fused store can release the
        /// container's reference first and grow the buffer in place.
        concat_append: bool,
        /// Slice 2b (`docs/scalar-array-sharing.md`): this store is a
        /// `=`-reference share of an array/hash element (`@aoa[i] = @row` /
        /// `%h<k> = @row`). The RHS is compiled as a `:=` bind so the element
        /// holds a shared `ContainerRef` cell and the source is promoted, but
        /// the element is recorded as a *value* share (not a bind) so a later
        /// non-share reassignment (`@aoa[i] = 42`) REPLACES the slot instead of
        /// writing through the shared cell (raku value semantics).
        element_share: bool,
    },
    /// [`Self::IndexAssignExprNamed`] into a local the compiler resolved to
    /// `slot` (`local_map[name]` at emit time), so a shadowing inner-block
    /// `my @a` stores into its own slot. When the running code declares the
    /// variable, the store operates on the slot itself (ADR-14632); an
    /// aliased or lane-shared target still stores by `name_idx`.
    IndexAssignLocal {
        slot: u32,
        name_idx: u32,
        is_positional: bool,
        /// As [`Self::IndexAssignExprNamed`]'s.
        index_first: bool,
        /// As [`Self::IndexAssignExprNamed`]'s.
        concat_append: bool,
        /// As [`Self::IndexAssignExprNamed`]'s.
        element_share: bool,
    },
    /// Assign through a pseudo-stash with a literal key: `MY::<$x> = v`,
    /// `PROCESS::<$x> = v`. Stack: `[value] → [value]`.
    ///
    /// `stash_name_idx` is the constant-pool index of `MY::` or `PROCESS::`, and
    /// `key_name_idx` that of the key with its sigil. `PROCESS::` sets the
    /// process-level dynamic variable; `MY::` assigns the named lexical (its slot
    /// when it has one, else `env`, with the usual `@`/`%` coercion, read-only
    /// and type checks). Any other stash is an error.
    IndexAssignPseudoStashNamed {
        stash_name_idx: u32,
        key_name_idx: u32,
    },
    /// Runtime-key variant of `IndexAssignPseudoStashNamed` (e.g.
    /// `PROCESS::{$k} = v`, how a `//=`/`||=` compound assign desugars the
    /// subscript into a temp). Stack: `[..., value, key]`.
    IndexAssignPseudoStashKeyed { stash_name_idx: u32 },
    /// Element-for-mutation load for `@a[i].push(...)` / `%h<k>.pop` etc.:
    /// read the element like a plain subscript; with `autoviv` set (push/
    /// append/unshift/prepend), a missing element (Nil / Any / Mu hole) is
    /// autovivified to a fresh empty Array through the normal index-assign
    /// machinery and the stored shared node is yielded. Elements of a
    /// parameterized container (`my Array of Int @x`) get the element type
    /// tagged onto their node so the method's own type check fires. The
    /// following method call mutates the element's node in place (container
    /// identity §3.2), so no post-call writeback is emitted.
    /// Stack: `[container, key] → [element]`
    IndexElemAutoviv {
        name_idx: u32,
        is_positional: bool,
        /// §1.4 shadow-slot (same contract as `IndexAssignExprNamed`).
        target_slot: Option<u32>,
        /// Autovivify a missing element to an empty Hash instead of an
        /// empty Array. Used for the *intermediate* levels of a nested
        /// subscript chain (`%h<a><b>.push`): the fresh container's kind
        /// follows the NEXT subscript (positional → Array, associative →
        /// Hash), while the final level always vivifies an Array.
        viv_hash: bool,
    },

    // -- Assignment as expression --
    /// Assignment as expression to a NAMED (env) variable. The constant index
    /// names the target; the value is on the stack and stays there as the
    /// expression's result.
    ///
    /// The flag marks a `$.attr` **read-modify-write** (`$.x *= 2`), which raku
    /// resolves differently from the simple `$.x = v` this same op carries: `$.`
    /// is `self.attr` *itemized*, and for a non-`rw` scalar accessor the
    /// itemization is a throwaway `Scalar`, so the write lands in the throwaway
    /// -- the attribute is unchanged and NOTHING is thrown, while the simple
    /// assignment (compiled without the itemize wrapper) dies
    /// `X::Assignment::RO`. Only the runtime knows the invocant's class, so the
    /// compiler ships the operator's identity here and
    /// `check_dot_twigil_accessor_writable` decides.
    AssignExpr(u32, bool),
    /// `.=` metaop on the topic `$_` (`$_ = $_.meth`). Like `AssignExpr` of `_`,
    /// but bypasses the read-only mark a whole-container topic (`given @a`) puts
    /// on `$_` and, for such a topic, writes the reassigned value straight through
    /// to the `@`/`%` source container. The operand (the method result) is on the
    /// stack; the constant index names `_`.
    TopicDotAssign(u32),
    /// Assignment as expression for local variable (indexed slot)
    AssignExprLocal(u32),
    /// Fused compound assignment to a NAMED (env) scalar: `$x OP= rhs`.
    /// The rhs has already been compiled and sits on top of the stack.
    /// Performs a read-modify-write of the named variable (`old OP rhs`),
    /// using an atomic locked RMW when the variable holds a shared
    /// `ContainerRef` cell (Track C cross-thread atomicity), and leaves the
    /// new value on the stack. Emitted only for plain env-named scalars
    /// (local slots and literal `$x = $x + y` are excluded for perf).
    ///
    /// `identity` carries the METAOP_ASSIGN zero-argument seed the unfused form
    /// would have applied through `OpCode::MetaAssignIdentity`; it is `None`
    /// for a literal `$x = $x OP y` (which has no metaop semantics) and for the
    /// operators that have no identity of their own (`~=`, `min=`, ...).
    AtomicCompoundVar {
        name_idx: u32,
        op: CompoundBaseOp,
        identity: Option<crate::token_kind::MetaAssignIdentity>,
    },
    /// Nested index assignment: `var[outer][inner] = value` (sigil included in name).
    /// `outer_positional` is true if the outer subscript was `[...]` (positional),
    /// false if `{...}` / `<...>` (associative). `inner_positional` is the same
    /// for the inner subscript. Used to decide autovivification kind
    /// (Array vs Hash) for missing intermediate containers.
    IndexAssignExprNested {
        name_idx: u32,
        outer_positional: bool,
        inner_positional: bool,
        /// The compiler-resolved local slot of the target variable
        /// (`local_map[name]` at emit time), `None` for a non-local. A slot the
        /// code declares supplies the store's type constraint (ADR-13757).
        target_slot: Option<u32>,
    },
    /// Deep nested index assignment (3+ levels): `@a[i][j][k]... = val`
    /// Stack: [value, idx_n (outermost), idx_n-1, ..., idx_1 (innermost)]
    /// `depth` is the total number of subscript levels.
    /// `positional_flags_idx` is a constant index holding a Array of booleans
    /// encoding is_positional for each level from innermost to outermost.
    IndexAssignDeepNested {
        name_idx: u32,
        depth: u32,
        positional_flags_idx: u32,
        /// As [`Self::IndexAssignExprNested::target_slot`].
        target_slot: Option<u32>,
    },
    /// Generic index assignment on a stack-computed target.
    /// Stack: `[target, index, value]` → assigns value to `target[index]`.
    /// Supports callframe .my hash writeback for dynamic variables.
    IndexAssignGeneric {
        /// Whether the computed target was reached through `[...]` rather
        /// than associative indexing. A producer Seq can only write through
        /// its positional element cells.
        is_positional: bool,
    },
    /// Raise `X::Assignment::RO` ("Cannot modify an immutable value"). Stack:
    /// `[] → …`; the op never falls through, and the right-hand side is not
    /// evaluated.
    ///
    /// Emitted for an assignment the compiler already knows is to a read-only
    /// target: `&foo = sub { ... }` for a routine that is not a local or an
    /// attribute, and assignment to `$*PID`.
    AssignReadOnly,
    /// Check if a variable is readonly; throw if so (for assignment to readonly params).
    CheckReadOnly(u32),
    /// [`OpCode::CheckReadOnly`] for a read-modify-write (`$x OP= v`,
    /// `$x .= meth`): a name bound to an immutable value reports that value,
    /// "Cannot modify an immutable Str (a)", where a plain `=` says "Cannot
    /// assign to an immutable value", as rakudo does (#18986).
    CheckReadOnlyModify(u32),
    /// `v = rhs` where `v` is a source-level sigilless name (`my \v`,
    /// `-> \v`): when `v` is bound to a mutable `Array`/`Hash`, pop the RHS,
    /// store it into that aggregate in place (`Array.STORE` / `Hash.STORE`)
    /// and push the aggregate, so the store that follows re-seats the same
    /// object. Anything else leaves the stack untouched. Stack: `[rhs] →
    /// [rhs']`. `slot` is the name's local slot (`u32::MAX` when it is not a
    /// local of this code and lives in `env`).
    SigillessAggregateStore { name_idx: u32, slot: u32 },
    /// `$t OP= v` where some `:=` of the unit names `$t`: when `$t` (local
    /// `slot`, or a free name when that is `u32::MAX`) is bound to a mutable
    /// `Array`/`Hash` itself, replace `v` with it after storing `v` into it,
    /// and push True. Otherwise push False.
    BoundAggregateStore { name_idx: u32, slot: u32 },
    /// The store half of `call() OP= v` (`ast::call_result`): pop the value
    /// and store it into the container the local `slot` was bound to, which is
    /// what the call returned. A value that is no container is refused, naming
    /// it. Stack: `[value] → [stored]`.
    AssignThroughLocal(u32),
    /// Whether the local `slot`, bound to what a call returned, holds
    /// something [`OpCode::AssignThroughLocal`] can store into. Stack:
    /// `[] → [Bool]`.
    LocalHoldsContainer(u32),
    /// `++`/`--` on what a call returned: step the container the local `slot`
    /// was bound to. `label_idx` is the operator (`postfix:<++>`), which a
    /// value that is no container is refused with. Stack: `[] → [answer]`.
    StepThroughLocal { slot: u32, label_idx: u32 },
    /// Settle a just-declared sigilless term's mutability from what it was
    /// actually bound to, marking it readonly when that is a plain VALUE.
    ///
    /// Raku decides a sigilless name's mutability from the binding, not from the
    /// syntax of the right-hand side: `my \x := @a[0]` aliases a real element
    /// container and `x = 9` writes through, while `my \x := 5` and
    /// `my \x := $s.uc` bind an immutable value and the same write dies with
    /// "Cannot modify an immutable Int (5)". The compiler cannot tell an `is rw`
    /// accessor call from an ordinary one, so the test is necessarily made here.
    ///
    /// Judge whether a sigilless declaration's bind SOURCE — on top of the
    /// stack — denotes a container, and leave that verdict (a `Bool`, true
    /// when writable) just below the source for the
    /// [`OpCode::MarkSigillessBind`] with `from_stack` that follows the store:
    /// `[v] → [verdict, v]`. A source judged a plain value also sets the
    /// `BOUND_VALUE` mark the store's bound-term lane reads. Emitted by the
    /// declaration itself before its store; see that opcode for why the pair
    /// brackets the store.
    MarkSigillessBindSource,
    /// Emitted right after the declaration, this writes the ordinary
    /// `__mutsu_sigilless_readonly::<name>` marker the parser used to set
    /// statically, so every existing consumer (`CheckReadOnly` in any frame, the
    /// `++`/`--` mutability gate, the redeclaration clear) keeps working
    /// unchanged. It only ever RAISES the marker: a bind whose source is itself
    /// readonly has already set it, and that must not be lowered.
    ///
    /// The BIND SOURCE, not the destination slot, is the oracle — which is why
    /// [`OpCode::MarkSigillessBindSource`] runs before the store and leaves its
    /// verdict on the stack for this op to pop (`from_stack`).
    /// This op used to derive the answer itself by asking whether the slot now
    /// held a container, which is ambiguous: a slot also becomes a
    /// `ContainerRef` for reasons that have nothing to do with this bind.
    /// Same-named `my` lexicals in one compiled unit share ONE slot, so when any
    /// of them is written by a directly-nested named sub
    /// (`needs_cell_named_sub` — name-keyed, and a name is all that is available
    /// while same-named locals collapse onto one slot), EVERY declaration
    /// through that slot is boxed at its declaration site by
    /// `box_decl_local_cell`. `my \x := $s.uc` in a sibling block then read back
    /// a `ContainerRef` and stayed writable, so the assignment raku refuses
    /// silently succeeded. The bind source cannot be confused that way; the
    /// slot inspection survives only as the fallback for a `MarkSigillessBind`
    /// whose declaration emitted no source op (`from_stack: false`).
    MarkSigillessBind { name_idx: u32, from_stack: bool },
    /// Write the `__mutsu_sigilless_readonly::<name>` marker of a readonly
    /// sigilless term declaration (`my \x = EXPR` in a loop or routine body):
    /// `true` after the store, `false` before it to clear a previous
    /// iteration's mark. The key is the string constant at `key_idx`, known at
    /// compile time, so this is one pre-interned env insert instead of the
    /// general string-keyed `SetGlobal` store (`set_env_with_main_alias` and its
    /// package/alias probes), which cost ~24k instructions per declaration
    /// (#17376).
    /// `slot` is the term's local slot (`u32::MAX` if it has none): a
    /// [`CompiledCode::lean_readonly_term_slot`] keeps its readonly state in
    /// the slot's compile-time flags instead, and the op writes nothing.
    // Cost: O(1).
    SetTermMark { key_idx: u32, on: bool, slot: u32 },
    /// Mark a variable as readonly (for `:=` binding / `constant`). The
    /// [`ReadonlyKind`] records *why*, which decides the exception an
    /// assignment through the name throws.
    ///
    /// The third operand is the variable's local slot, `None` when it has none
    /// or the op does not know it: a variable of an enclosing block that has
    /// the same name keeps its own binding decision.
    MarkVarReadonly(u32, ReadonlyKind, Option<u32>),

    // -- Loops (compound opcodes) --
    /// While loop. Condition opcodes follow at [ip+1..cond_end).
    /// Body opcodes at [cond_end..body_end). VM loops internally.
    WhileLoop {
        cond_end: u32,
        body_end: u32,
        label: Option<String>,
        collect: bool,
        isolate_topic: bool,
    },
    /// For loop. Iterable value must be on stack.
    /// Body opcodes at [ip+1..body_end). VM iterates internally.
    /// The spec is boxed to keep `size_of::<OpCode>()` small (see `ForLoopSpec`).
    ForLoop(Box<ForLoopSpec>),
    /// Restore the single named for-loop param's prior binding, deferred until
    /// after the loop's LAST/post phasers have run (which must still see the
    /// param bound to its final iteration value). Pairs with the push the
    /// ForLoop opcode performs on normal completion. No-op if nothing pending.
    RestoreForParam,
    /// C-style loop: [cond opcodes][body opcodes][step opcodes].
    /// Layout after CStyleLoop: cond at [ip+1..cond_end), body at [cond_end..step_start),
    /// step at [step_start..body_end).
    CStyleLoop {
        cond_end: u32,
        step_start: u32,
        body_end: u32,
        label: Option<String>,
        collect: bool,
    },

    // -- Given/When/Default --
    /// Enter a slot-closed, when-free given/with body in the enclosing range.
    /// Stack: `[topic] -> []`. `GivenLeave` closes it and pushes one result.
    GivenEnter {
        slot: u32,
        topic_readonly: bool,
        tagged_source: bool,
        /// A flattened ladder whose clauses or matchers may call user code:
        /// where a callee's `succeed` / `proceed` resumes (ADR-22515 D4).
        catch: Option<Box<LadderCatch>>,
    },
    /// Close `GivenEnter`, leaving the body's last value or `Nil` on the stack.
    GivenLeave,
    /// `given EXPR { ... }` (and the `with`/`without` topicalizers) as one
    /// compound op. Stack: `[topic] → [result]`.
    ///
    /// Layout: `[topic expr] [Given] [body..] ← body_end`. Pops the topic,
    /// binds it as `$_` (read-only unless it is a bare scalar variable), and
    /// runs the body region `ip+1 .. body_end` itself; execution resumes at
    /// `body_end`. A matching `when`/`default` inside ends the body early:
    /// its succeed signal is caught here and its value becomes the result.
    /// Otherwise the result is the body's last value, or `Nil`. Exactly one
    /// value is pushed on every normal exit, so a statement-position `given`
    /// can be followed by an unconditional `Pop`.
    ///
    /// On exit the previous `$_`, `when`-matched flag and topic-source
    /// bookkeeping are restored, and a topic that aliases a variable or an
    /// element (`given $x`, `given %h<k>`, `given @a -> @p`) has its final
    /// value written back to that source.
    Given {
        /// Absolute op index one past the body: where execution resumes.
        body_end: u32,
        /// When true, the topic (`$_`) is read-only: assigning to it (`$_ = ...`)
        /// must fail. True for every topic except a bare scalar variable
        /// (`given $x { $_ = 9 }` aliases `$x` rw); `given @a`/`given 42`/
        /// `given expr()` are all read-only in Raku (container *mutation* like
        /// `.push` is still allowed and propagates).
        topic_readonly: bool,
        /// For a pointy block (`given @a -> @p { ... }`), the env name of the
        /// parameter aliased to the topic. When set, the topic-source writeback
        /// reads this parameter's final value (instead of `$_`) and writes it
        /// back to the source, so `@p.push` / `@p[0]=v` propagate to `@a`. The
        /// parser emits a synthetic bound declaration at the body head and the
        /// compiler records the declared name here. `None` for non-pointy `given`.
        pointy_param_idx: Option<u32>,
        /// Whether the synthetic pointy declaration restores the enclosing
        /// `$_` immediately after reading the given topic. `is copy` bindings
        /// need this even though they do not use `pointy_param_idx` writeback.
        restore_outer_topic: bool,
        /// Whether the body contains a synthetic declaration that reads the
        /// active topic through [`OpCode::GetGivenPointyTopic`].
        has_pointy_topic_binding: bool,
        /// A scalar pointy parameter that is the topic's own container (`given
        /// $x -> $v is rw`), not a value written back at exit.
        pointy_rw: bool,
        /// Whether the topic expression ends in a `TagContainerRef` naming
        /// the topic's source variable. Only then does this op take the
        /// container-ref register; otherwise it discards whatever an earlier
        /// expression-context assignment left there (`while foo() -> $x`
        /// lowers to `while ($x = foo())`), which would make a pointy body's
        /// final parameter value write back into that unrelated variable.
        tagged_source: bool,
        /// The local slot of a slot-closed body's `$_` (ADR-19613): the body
        /// reads its topic from this slot only, so the op stores the topic
        /// there and binds nothing by name. `None`: the env-held `$_`.
        topic_slot: Option<u32>,
    },
    /// `$target := $source` between two plain, untyped scalar locals of the
    /// routine (ADR-9291 D3): the fused form of `MarkScalarBindContext;
    /// MarkRebindContext; GetLocal(source); ContainerizePair; WrapVarRef {
    /// name_idx, slot: source }; SetLocal(target)`. Binds slot to slot when
    /// neither slot has a name-based reader and the source already holds its
    /// cell; otherwise runs those six ops. Stack: `[] -> []`.
    ///
    /// With `lex_free` (ADR-9291 D11), `$target := $outer` of a variable the
    /// chunk does not own: the fused ops read it by name (`GetGlobal(name_idx)`)
    /// and wrap it by name (`WrapVarRef { name_idx, slot: u32::MAX }`).
    /// `source` is `u32::MAX` until the routine's finalize gives the name a
    /// `GetLexFree` slot (`apply_lexsub_free_slot_plan`), then that slot, read
    /// as `GetLexFree { slot: source, name_idx, kind: Scalar }`. Analyses
    /// count it as a by-name read of `name_idx`.
    BindLocalScalar {
        target: u32,
        source: u32,
        name_idx: u32,
        lex_free: bool,
    },
    /// `$target := @source` / `$target := %source` between a plain, untyped
    /// scalar local and a plain `@`/`%` local of the routine (ADR-9291 K0):
    /// the fused form of `MarkScalarBindContext; MarkRebindContext;
    /// GetLocal(source); Decont; ContainerizePair; WrapVarRef { name_idx,
    /// slot: source }; SetLocal(target)` (no `Decont` for a `%` source:
    /// `decont` says which). When an earlier run of the same bind already
    /// left every home of both names as that store would, the op does
    /// nothing; otherwise it runs those ops. Stack: `[] -> []`.
    BindLocalAggregate {
        target: u32,
        source: u32,
        name_idx: u32,
        decont: bool,
    },
    /// The store of `$t := <value>` (ADR-9291 D3, stage K0): the value is on
    /// the stack, the bind marks are set, and `target` is a plain, untyped
    /// scalar local. Binds the value in a readonly binding cell straight into
    /// the slot when the general store would do just that; otherwise runs
    /// `ContainerizePair; SetLocal(target)`. With `marks_folded`, the two
    /// bind marks were folded into this op (the source is one pure load), so
    /// it sets them itself before running the general store.
    BindLocalValue { target: u32, marks_folded: bool },
    /// The test of one clause of a flattened `when`/`default` ladder
    /// (ADR-22515 D2). Stack: `[matcher] -> [Bool]`. Smartmatches the topic
    /// held in `slot` against the matcher, as [`Self::When`] does, and pushes
    /// whether it matched; a `JumpIfFalse` to the next clause follows, and the
    /// clause body ends with a `Jump` to the ladder's `GivenLeave`.
    WhenTest {
        slot: u32,
        matcher_kind: WhenMatcherKind,
    },
    /// `when MATCHER { ... }` as one compound op. Stack: `[matcher] → [v]`
    /// on the non-matching and `proceed` paths; a matching clause exits by
    /// raising the succeed signal instead.
    ///
    /// Layout: `[matcher expr] [When] [body..] ← body_end`. Pops the
    /// matcher and smartmatches the current topic against it (`when *`
    /// always matches). On a match it runs the body `ip+1 .. body_end`,
    /// records the match, and raises the succeed signal carrying the body's
    /// value, which the enclosing [`Self::Given`] (or `for` iteration)
    /// catches. A `proceed` inside the body pushes `Nil` and continues after
    /// the clause. A non-matching clause pushes the falsy value selected by
    /// `matcher_kind` and continues at `body_end`. The postfix
    /// `STMT when COND` form never raises succeed: it pushes the body's
    /// value on a match and an empty `Slip` otherwise.
    When {
        /// Absolute op index one past the body: where a non-matching clause
        /// resumes.
        body_end: u32,
        /// True for the postfix `STMT when COND` spelling. Rakudo lowers that
        /// to a plain conditional, so it is not a `when` *clause*: a `proceed`
        /// raised inside it must keep unwinding to the nearest real `when`
        /// clause instead of being consumed here. See `Stmt::When`'s field.
        statement_modifier: bool,
        /// How the matcher was *written* — which selects the falsy value a
        /// non-matching clause pushes (ADR-0052 §2.4). See [`WhenMatcherKind`].
        matcher_kind: WhenMatcherKind,
    },
    /// `default { ... }` as one compound op: an always-matching
    /// [`Self::When`]. Stack: `[] → []` when it completes, since it exits by
    /// raising the succeed signal carrying the body's value; a `proceed`
    /// inside it pushes `Nil` and continues at `body_end` instead.
    ///
    /// Layout: `[Default] [body..] ← body_end`. The body `ip+1 .. body_end`
    /// is run by the op itself.
    Default {
        /// Absolute op index one past the body.
        body_end: u32,
    },

    // -- Repeat loop (compound opcode) --
    /// `repeat { ... } while COND` / `repeat { ... } until COND` (and the
    /// `repeat while COND { ... }` spellings) as one compound op. Stack:
    /// `[] → []`.
    ///
    /// Layout: `[RepeatLoop] [body..] ← cond_end [cond..] ← body_end`.
    /// The op runs the loop itself: the body first, unconditionally, then
    /// the condition region, which leaves one value whose truthiness decides
    /// whether to go round again (`until` is compiled as a negated
    /// condition; a missing condition is `LoadTrue`). The body's stack is
    /// truncated after every iteration. `next`, `last` and `redo` signals
    /// whose label matches `label` (or carry none) are handled here;
    /// anything else propagates. `state` variables declared in the loop are
    /// re-initialized when the statement is entered afresh.
    RepeatLoop {
        /// Absolute op index where the body ends and the condition begins.
        cond_end: u32,
        /// Absolute op index one past the condition: where execution
        /// resumes after the loop.
        body_end: u32,
        /// The loop's label (`OUTER: repeat { ... }`), matched against a
        /// labelled `next`/`last`/`redo`.
        label: Option<String>,
    },

    // -- Environment variable access --
    /// Read an environment variable, `%*ENV<KEY>` with a literal key. Stack:
    /// `[] → [value]`.
    ///
    /// The operand is the constant-pool index of the key. `%*ENV` is consulted
    /// first; a key it lacks (or a `%*ENV` that is not a Hash) falls back to the
    /// process environment, whose value is `val()`-coerced into an allomorph. A
    /// missing key reads as `Nil`.
    GetEnvIndex(u32),

    // -- Exists check --
    /// `%*ENV<KEY>:exists` with a literal key and no other adverb. Stack:
    /// `[] → [Bool]`. True when `%*ENV` or the process environment has the key,
    /// so a key deleted from `%*ENV` but still set in the process still exists.
    ExistsEnvIndex(u32),
    /// Plain `:exists` on a term that is not a subscript. Stack: `[value] →
    /// [Bool]`: the value's truthiness. Subscripted forms use
    /// [`Self::ExistsIndexAdv`] and friends.
    ExistsExpr,
    /// Rich :exists adverb with flags.
    /// Stack: `[target, index]` or `[target, index, arg]` or `[target]` (zen).
    /// Flags: bit0=negated, bit1=has_arg, bit2=is_zen,
    ///        bits 4-7=adverb (0=None,1=Kv,2=NotKv,3=P,4=NotP,5=NotV,
    ///                         6=InvalidK,7=InvalidNotK,8=InvalidV),
    ///        bits 8-9=subscript kind (0=Unknown, 1=Positional `[ ]`,
    ///                                 2=Associative `{ }` / `< >`),
    ///        bit 12=`:delete` follows ([`EXISTS_THEN_DELETE`])
    ///
    /// The subscript kind is what lets the VM tell `$c[0]` from `$c{0}` on a
    /// target that is Associative but not Positional: raku reads the former
    /// through `Any.EXISTS-POS` (the value is a one-element list holding
    /// itself) and the latter as a key lookup.
    ExistsIndexAdv(u32),
    /// Variant of ExistsIndexAdv that knows the array variable name and
    /// consults the deleted-index tracker so `:delete` can report a slot
    /// as missing even though the slot still holds a type-object hole.
    /// Layout: (name_idx, flags) — same flag encoding as ExistsIndexAdv.
    ExistsIndexNamedAdv { name_idx: u32, flags: u32 },

    // -- Reduction ([+] @arr) --
    /// The operand indexes [`CompiledCode::reduction_specs`], NOT the constant
    /// pool: a reduction's scan / negation / reverse / thunked-short-circuit
    /// markers and its Unicode-folded base operator are all decided by
    /// [`crate::compiled_operator::ReductionSpec::lower`] at compile time. See
    /// that module for why the operator is not a `Value::Str` constant.
    Reduction(u32),

    // -- Magic variables --
    /// Push the enclosing routine (`&?ROUTINE`). Stack: `[] → [Routine]`.
    ///
    /// Emitted only for `Expr::RoutineMagic`, which the parser no longer builds:
    /// `&?ROUTINE` compiles to [`Self::GetCodeVar`] (`?ROUTINE`), so the op is
    /// unreachable from source. It pushes the innermost non-pointy routine
    /// frame's code object, or throws "Undeclared name" when there is none.
    RoutineMagic,
    /// Push the enclosing block (`&?BLOCK`). Stack: `[] → [Block]`.
    ///
    /// Like [`Self::RoutineMagic`], emitted only for an `Expr` variant the parser
    /// no longer builds (`&?BLOCK` compiles to [`Self::GetCodeVar`]), so it is
    /// unreachable from source.
    BlockMagic,

    // -- Substitution (s///) --
    /// Destructive substitution on the topic: `s/pat/repl/`,
    /// `s[pat] = EXPR` and `ss/.../.../`. Stack: `[Code?, Nth?, X?] → [result]`
    /// (the replacement thunk and the `:nth`/`:x` values, each when present).
    ///
    /// The subject is always `$_`; `$x ~~ s///` topicalizes `$x` around the
    /// op and writes it back. `$_` is written only when something matched
    /// (a read-only topic raises `X::Assignment::RO`; an aliased `for`
    /// topic writes through to its element). `$/` and the capture variables
    /// are set. The result is the `Match`; under `:g`, `:x` or a multi-value
    /// `:nth` it is a `List` of Matches (possibly empty); a non-list form
    /// that matched nothing pushes `Nil`, as in Rakudo (`$x ~~ s///` reports
    /// that failure as `False`).
    /// Runs `exec_subst_op` → `run_subst`, shared with
    /// [`Self::NonDestructiveSubst`].
    Subst {
        /// Constant-pool index of the regex source text. `:i`, `:m`, `:s`
        /// and `:ratchet` are not fields: the parser prepends them to this
        /// text as inline adverbs.
        pattern_idx: u32,
        /// Constant-pool index of the raw replacement source text, parsed at
        /// run time as a `qq` string (cached) and, when it interpolates,
        /// evaluated once per match with `$/` bound to that match.
        replacement_idx: u32,
        /// `:ii` / `:samecase`: give the replacement the case pattern of the
        /// matched text.
        samecase: bool,
        /// `:s` / `ss///`: passed to the replacement transform too.
        sigspace: bool,
        /// `:mm` / `:samemark`.
        samemark: bool,
        /// `:ss` / `:samespace`.
        samespace: bool,
        /// `:g` / `:global`.
        global: bool,
        /// The `:nth` argument's value is on the stack, above the
        /// replacement thunk (`[Code?, Nth] → …`).
        nth: bool,
        /// The `:x` argument's value is on the stack, above `:nth`'s
        /// (`[Code?, Nth?, X] → …`).
        x: bool,
        /// `:c(N)` / `:pos(N)` (#18892): 0 when neither is written; else the
        /// start's value is on the stack above `:x`'s (`[Code?, Nth?, X?,
        /// Start] → …`), and 2 marks `:pos`, which anchors the first match.
        start: u8,
        /// The replacement is an assignment-form thunk (`s[pat] = EXPR`), not
        /// a `qq` string (see `Expr::Subst::replacement_thunk`): its compiled
        /// closure is on the stack (`[Code] → …`), called once per match, and
        /// `replacement_idx` names an empty string.
        replacement_thunk: bool,
        /// The pattern's interpolating `"..."` atoms, lowered to qq thunks
        /// (`crate::regex_qq_atoms`): (`MetaNs::RegexQq` key, local slot of
        /// the thunk), installed around the match like a regex literal's
        /// `LoadRegexClosure` captures. `None` when the pattern has none.
        qq_thunks: Option<Arc<Vec<(Symbol, u32)>>>,
    },

    // -- Non-destructive substitution (S///) --
    /// Non-destructive substitution, `S/pat/repl/` and `S[pat] = EXPR`.
    /// Stack: `[Code?, Nth?, X?] → [Str]`.
    ///
    /// Same operands and matching as [`Self::Subst`], but `$_` is only
    /// read: the substituted text is pushed (the unchanged subject when
    /// nothing matched). `$/` and the capture variables are still set, and
    /// unlike `s///` a literal left of `~~` never raises
    /// `X::Assignment::RO`.
    NonDestructiveSubst {
        /// Constant-pool index of the regex source text. `:i`, `:m`, `:s`
        /// and `:ratchet` are not fields: the parser prepends them to this
        /// text as inline adverbs.
        pattern_idx: u32,
        /// Constant-pool index of the raw replacement source text, parsed at
        /// run time as a `qq` string (cached) and, when it interpolates,
        /// evaluated once per match with `$/` bound to that match.
        replacement_idx: u32,
        /// `:ii` / `:samecase`: give the replacement the case pattern of the
        /// matched text.
        samecase: bool,
        /// `:s` / `ss///`: passed to the replacement transform too.
        sigspace: bool,
        /// `:mm` / `:samemark`.
        samemark: bool,
        /// `:ss` / `:samespace`.
        samespace: bool,
        /// `:g` / `:global`.
        global: bool,
        /// The `:nth` argument's value is on the stack, above the
        /// replacement thunk (`[Code?, Nth] → …`).
        nth: bool,
        /// The `:x` argument's value is on the stack, above `:nth`'s
        /// (`[Code?, Nth?, X] → …`).
        x: bool,
        /// `:c(N)` / `:pos(N)` (#18892): 0 when neither is written; else the
        /// start's value is on the stack above `:x`'s (`[Code?, Nth?, X?,
        /// Start] → …`), and 2 marks `:pos`, which anchors the first match.
        start: u8,
        /// The replacement is an assignment-form thunk (`s[pat] = EXPR`), not
        /// a `qq` string (see `Expr::Subst::replacement_thunk`): its compiled
        /// closure is on the stack (`[Code] → …`), called once per match, and
        /// `replacement_idx` names an empty string.
        replacement_thunk: bool,
        /// The pattern's interpolating `"..."` atoms, lowered to qq thunks
        /// (`crate::regex_qq_atoms`): (`MetaNs::RegexQq` key, local slot of
        /// the thunk), installed around the match like a regex literal's
        /// `LoadRegexClosure` captures. `None` when the pattern has none.
        qq_thunks: Option<Arc<Vec<(Symbol, u32)>>>,
    },

    // -- Transliteration (tr///) --
    /// Transliteration of the topic, `tr/from/to/` and `TR/from/to/`.
    /// Stack: `[] → [result]`.
    ///
    /// Runs the pure `crate::builtins::transliterate::transliterate` on `$_`.
    /// `tr///` writes the result back to `$_` (`X::Assignment::RO` for a
    /// read-only topic outside a smartmatch) and pushes a `StrDistance`
    /// (`before`/`after`, stringifying to the new text); `TR///` pushes the
    /// new `Str` and writes `$_` only as the right side of `~~`, so
    /// `$v ~~ TR///` updates `$v`. On a smartmatch right side the op marks its
    /// result so `~~` returns it instead of comparing.
    Transliterate {
        /// Constant-pool index of the raw from-spec (ranges such as `a..z`
        /// are expanded at run time).
        from_idx: u32,
        /// Constant-pool index of the raw to-spec.
        to_idx: u32,
        /// `:d`: delete from-characters that have no counterpart.
        delete: bool,
        /// `:c`: complement the from-set.
        complement: bool,
        /// `:s`: squash runs of the same replacement character.
        squash: bool,
        /// `true` for `TR///`.
        non_destructive: bool,
    },

    // -- Take (gather/take) --
    /// The `take EXPR` / `take-rw EXPR` statement. Stack: `[value] → []`.
    ///
    /// Inside a `gather` the value is appended to the gather's result
    /// directly (`Interpreter::take_value`; a `Slip` is flattened in). With
    /// no enclosing gather, or when the innermost `CONTROL` handler can take
    /// `CX::Take`, it raises the `CX::Take` control signal instead. For
    /// `take-rw $x` the operand was loaded with [`Self::GetScalarContainer`],
    /// so the gathered item is the variable's container. `take |EXPR` and a
    /// `take` used for its value (`(take 5)`) compile to a call of the
    /// `take` builtin instead. The op records its resume point, so
    /// `CONTROL { .resume }` and a suspended lazy gather continue after it.
    Take,
    /// Pop the value of one iteration of a loop used as an expression and
    /// append it to that loop's own sequence (`GatherMode::Loop`), the
    /// innermost collector. Suspends a lazy pull as [`Self::Take`] does.
    TakeLoopValue,

    // -- Package scope --
    /// The body of a `package` / `module` / `grammar` block (not a `unit`
    /// declaration). Stack: `[] → []`.
    ///
    /// `name_idx` is the constant-pool index of the fully qualified package
    /// name, made current for the body `[ip+1, body_end)`; execution resumes at
    /// `body_end`. On exit `env` and the locals are restored, keeping
    /// `::`-qualified writes and writes to outer non-`our` variables, and the
    /// block's new plain lexicals are recorded in `package_lexicals` so the
    /// package's subs can still read them. The declaration ops
    /// (`RegisterPackage`, `SetPackageKind`, ...) are emitted before this op.
    ///
    /// `lexicals_idx` is [`NO_PACKAGE_LEXICALS`] for a declaration's own body.
    /// For the run-time part of a body the BEGIN prologue split off (ADR-0134,
    /// `Stmt::PackageRuntimeBody`) it is the constant-pool index of the
    /// body's `my` lexicals, newline-joined: they are bound from the
    /// package's static store for the body, written back to it on exit, and
    /// a same-named outer binding is restored.
    ///
    /// `decls_idx` is the constant-pool index of the names the body's own
    /// scope declares (an Array of Str), or `u32::MAX` when it declares none.
    /// Those are bindings of the body, never writes to a same-named enclosing
    /// lexical, so the exit does not carry them out (#13428).
    ///
    /// `own_slots_idx` is the constant-pool index of the local slots the body
    /// binds itself (an Array of Int; `u32::MAX` for none): the slots first
    /// allocated while it was compiled, and the slots of the names its own
    /// scope declares. `slots_idx` indexes
    /// [`EnvConsumerSlots::package_scope_lists`]: the frame's local slots the
    /// exit saves and reconciles, filled in by `compute_needs_env_sync`.
    /// `u32::MAX` (not yet finalized) makes the exit save and reconcile every
    /// local slot.
    PackageScope {
        name_idx: u32,
        body_end: u32,
        lexicals_idx: u32,
        decls_idx: u32,
        own_slots_idx: u32,
        slots_idx: u32,
    },
    /// First op of the run-time part of a split package body (`PackageScope`
    /// with `lexicals_idx`) of which a nested scope declares some of the body's
    /// own variables again: load each slot listed in the constant `slots_idx`
    /// (an Array of Int) from the env by its name, so that the body's variable
    /// has a slot beside the nested one's (#23622). Stack: `[] → []`.
    SeedPackageBodySlots { slots_idx: u32 },
    /// Before (`publish`) and after a statement of a package body that declares
    /// variables of the body again in a scope of its own: put the body's, held
    /// in the slots listed in the constant `slots_idx` (an Array of Int), in
    /// the package's lexical store for the time being, where the body's
    /// routines find them (#23667). Stack: `[] → []`.
    ShadowedBodySlots { slots_idx: u32, publish: bool },
    /// Register a package name so it's accessible as a Package value.
    RegisterPackage { name_idx: u32 },
    /// Apply an `is` trait to an already registered type object.
    /// Pop the argument. With no package index, read the registered subset
    /// object beneath it, leaving it for the next trait.
    ApplyPackageTrait {
        package_idx: Option<u32>,
        trait_idx: u32,
        explicit_argument: bool,
    },
    /// Whether the traits of the type declaration whose `decl_id` the constant
    /// `site_idx` holds are still to run: they run once, however often the
    /// declaration is reached. In the `shell`, which registers a type before
    /// the code around it runs, they are left to the declaration itself while
    /// no handler is known. Stack: `[] → [Bool]`.
    ClaimTypeTraits { site_idx: u32, shell: bool },
    /// Record the declarator keyword (`package`/`module`/`grammar`) of a bare
    /// `Stmt::Package` so `.HOW` reports the matching metaclass.
    SetPackageKind {
        name_idx: u32,
        kind: crate::ast::PackageKind,
        declare_ancestors: bool,
    },
    /// Register a lexically-scoped (`my`) package type object.
    /// Same as RegisterPackage but marks the name as block-declared
    /// so it is cleaned up when the enclosing block scope exits.
    RegisterPackageMy { name_idx: u32 },
    /// Declare the lexical placeholder of a statically named `require Foo` on
    /// entry to its scope (see `compiler/require_stubs.rs`). A no-op when the
    /// name already resolves, so it never shadows a loaded module or a real
    /// declaration.
    DeclareRequireStub { name_idx: u32 },
    /// Register a package as a stub (body is `...`, `!!!`, or `???`).
    RegisterPackageStub { name_idx: u32 },
    /// Clear a package stub when the package is redefined with a real body.
    ClearPackageStub { name_idx: u32 },
    /// Switch the runtime `current_package` for the rest of the compilation
    /// unit, mirroring what the compiler does to its own `current_package` at a
    /// `unit module Foo;` / `unit package Foo;` declaration. Routine and package
    /// registration is keyed off the *runtime* package, so without this a unit
    /// module's routines register as `GLOBAL::name` and stay callable by their
    /// bare name from every consumer, `is export` or not (PLAN 8.22).
    SetCurrentPackage { name_idx: u32 },

    // -- Phaser --
    /// Register an END phaser. `site_id` ensures register-once semantics
    /// for END phasers inside closures that may be called repeatedly.
    PhaserEnd { idx: u32, site_id: u64 },
    /// Marks the start of a CHECK phaser body. If an error occurs before
    /// the matching `CheckPhaserEnd`, it is wrapped in X::Comp::BeginTime.
    CheckPhaserStart {
        /// IP of the CheckPhaserEnd instruction (jump target on error).
        end_ip: u32,
        /// `true` for a `BEGIN` body, `false` for `CHECK` (and the other
        /// BEGIN-time regions); names the phaser in X::Comp::BeginTime.
        is_begin: bool,
        /// The block a nested `BEGIN` was written in (`Stmt::Phaser::scope`),
        /// which a BEGIN-time `$*R.current-scope` answers (#17515); 0 for the
        /// unit's own scope.
        scope: u32,
        /// A statement-form BEGIN/CHECK phaser body, which leaves no value on
        /// the stack and so can be jumped over when the unit is the restart of
        /// one whose CHECK phase rewrote `$*CU` (#17676/#17681): the phaser
        /// already ran in the first compile. `false` for a constant
        /// initializer's region, whose value the following store needs.
        skip_on_restart: bool,
    },
    /// Marks the end of a CHECK phaser body.
    CheckPhaserEnd,

    // -- HyperMethodCall (».method) --
    /// `@a».foo(args)` / `@a>>.foo`: call a method on every element. Stack:
    /// `[target, a1, …, an] → [result]` (`n` = `arity`, last argument on
    /// top).
    ///
    /// The result mirrors the target's shape: a list of per-element results
    /// (recursing into nested lists by the nodal/deepmap rules), a Hash with
    /// the same keys, or a rebuilt QuantHash when the target is a
    /// Set/Bag/Mix (hypered over its weights). A Seq target is consumed.
    /// Hyper postfix forms arrive here as method names too: `@a»++` is
    /// `postfix:<++>`, `@a>>[0]` is `postcircumfix:<[ ]>`, and `@a>>[]` is the internal
    /// `__mutsu_hyper_zen`. Per element, a native method is tried first,
    /// then the interpreter's method dispatch (`call_method_*_with_temp_target`);
    /// target-level introspectors (`.WHAT`, `.HOW`, ...) run once on the whole
    /// target. In-place element mutations are written back to the variable.
    HyperMethodCall {
        /// Constant-pool index of the method name.
        name_idx: u32,
        /// Number of positional argument values on the stack.
        arity: u32,
        /// Constant-pool index of the method-call modifier (`?`, `+`, `*`,
        /// `^`, `!`), or `None` for a plain call.
        modifier_idx: Option<u32>,
        /// The name was written quoted (`».'WHAT'()`), so an introspector
        /// name is dispatched per element rather than once on the target.
        quoted: bool,
        /// The lvalue variable name when the hyper target is a plain `@`/`%`
        /// variable (`@a>>++`), so a mutating hyper writes back *precisely* to
        /// that binding (cell-write if bound, COW-detach otherwise) instead of
        /// the Arc-identity scan that over-reaches COW-shared copies. `None` for
        /// non-variable targets (`@b[0]>>++`, `(1,2,3)>>.uc`).
        target_name_idx: Option<u32>,
        /// ADR-0054 S3: `|EXPR` positions, baked the same way `CallMethod`'s
        /// `arg_sources_idx` is.
        arg_sources_idx: Option<u32>,
    },
    /// `@a».$m(args)` / `@a».&code`: a hyper method call whose method is a
    /// runtime value. Stack: `[target, method, a1, …, an] → [result]`.
    ///
    /// When the value is callable (a Sub, a Routine, or an instance with
    /// `CALL-ME`) it is applied to each element (`vm_call_on_value`), deeply
    /// unless the callable's name is a nodal builtin such as `elems`;
    /// otherwise it is stringified and dispatched by name as in
    /// [`Self::HyperMethodCall`], with the same result shapes.
    HyperMethodCallDynamic {
        /// Number of positional argument values on the stack.
        arity: u32,
        /// Constant-pool index of the method-call modifier, as in
        /// [`Self::HyperMethodCall`].
        modifier_idx: Option<u32>,
        /// ADR-0054 S3: `|EXPR` positions, baked the same way `CallMethod`'s
        /// `arg_sources_idx` is.
        arg_sources_idx: Option<u32>,
    },

    // -- HyperOp (>>op<<) --
    /// Infix hyper operator, `@a »+« @b` (and `>>op<<`, `»op»`, `«op«`,
    /// `«op»`). Stack: `[left, right] → [result]`.
    ///
    /// Walks both operands in parallel (`hyper_op_pair`): nested lists,
    /// Hashes (the dwim side picks the key set) and Pairs recurse, and each
    /// leaf pair goes to the shared infix evaluator `eval_infix_shape`, after
    /// a user `infix:<op>` candidate when an operand is an instance. A length
    /// mismatch on a non-dwim side raises `X::HyperOp::NonDWIM`; a lazy
    /// operand that sets the length raises `X::HyperOp::Infinite`. Assignment
    /// hypers (`@a »+=» 1`) emit this op with the base operator, followed by
    /// a store back into the left variable.
    HyperOp {
        /// The inner operator's canonical spelling, interned by the compiler
        /// (`crate::compiled_operator`) rather than pooled as a string the VM
        /// re-allocates per execution.
        op: Symbol,
        /// The left delimiter is `«` / `<<`, pointing at the left operand:
        /// that side is dwimmy, cycled or extended to the other side's length
        /// (`(1,2,3) «+« 1` is an error, `1 «+« (1,2,3)` is not).
        dwim_left: bool,
        /// The right delimiter is `»` / `>>`, pointing at the right operand:
        /// that side is dwimmy (`(1,2,3) »+» 1` is `(2 3 4)`).
        dwim_right: bool,
    },

    // -- HyperFuncOp (>>[&func]<<) --
    /// Hyper over a named function, `@a »[&f]« @b`. Stack: `[left, right] →
    /// [result]`, plus the left value and a Bool on top when `writeback` is
    /// set: True when the function changed the left value, which is then to
    /// be stored back.
    ///
    /// Each element pair is passed to the function, looked up as a lexical
    /// `&name` first (`dispatch_hyper_func_call`); Hash operands pair by key.
    /// Two scalar operands give a scalar result. A length mismatch is a plain
    /// error here, not `X::HyperOp::NonDWIM`.
    HyperFuncOp {
        /// Constant-pool index of the function name (a leading `&` is
        /// optional).
        name_idx: u32,
        /// As [`Self::HyperOp`]'s `dwim_left`.
        dwim_left: bool,
        /// As [`Self::HyperOp`]'s `dwim_right`.
        dwim_right: bool,
        /// When true, the left operand is a mutable lvalue: bind each element
        /// `rw` so a mutating code-ref (e.g. `&[+=]`) writes back, and push the
        /// (possibly mutated) left value on top of the result so the compiler
        /// can store it back into the lvalue.
        writeback: bool,
    },

    // -- MetaOp (Rop, Xop, Zop) --
    /// A binary `R`, `X` or `Z` meta-operator: `$a R- $b`, `@a X* @b`,
    /// `@a Z+ @b`, and bare `X`/`Z`. Stack: `[left, right] → [result]`.
    ///
    /// `R` applies the inner operator with the operands swapped; `X` builds
    /// the cross product and `Z` zips, each leaf going to `eval_infix_shape`,
    /// and both push a `Seq` (a lazy pipe stage when an operand is
    /// unbounded). With `meta = Reduce` it applies the operator once; that
    /// form is emitted for a `$x [op]= y` the parser cannot lower to an
    /// ordinary compound assignment, not for list reduction `[+] @a`. Chains
    /// of three or more `X`/`Z` operands use [`Self::MetaOpNary`].
    MetaOp {
        /// Which structural meta-operator wraps `op`. Typed, so the VM does
        /// not re-`match` a pooled `"R"` / `"X"` / `"Z"` string.
        meta: crate::compiled_operator::MetaKind,
        /// The inner infix's interned spelling (`""` or `","` for plain
        /// tuples).
        op: Symbol,
    },

    // -- X/Z meta-assignment (`@a X[+=] @b`, `@a Z[+=] @b`) --
    // The inner op is an in-place assignment operator. Each cross (X) or zip
    // (Z) pair mutates the corresponding left cell with the base op, in place.
    // Pops right and left, then pushes TWO values: the result Seq (the per-op
    // assignment values, bottom) and the mutated left container (top). The
    // compiler always pairs this with a store of the mutated container back
    // into the left lvalue, leaving the result Seq as the expression value.
    /// `X` or `Z` over an in-place assignment operator: `@a X[+=] @b`,
    /// `@a Z[+=] @b`. Stack: `[left, right] → [results, mutated_left]`.
    ///
    /// `op` is the full assignment spelling (`+=`, `min=`); the base operator
    /// is applied pair by pair through `eval_infix_shape`, `X` with the left
    /// index varying slowest and `Z` up to the shorter length. Operands are
    /// read eagerly. The compiler stores the top value (the mutated left
    /// value) back into the lvalue, which leaves the result `Seq` as the
    /// expression's value.
    ///
    /// `right_outer`: the operands were written the other way round (`@b XR-=
    /// @a`), so `X` walks the right one slowest.
    MetaOpAssign {
        meta: crate::compiled_operator::MetaKind,
        op: Symbol,
        right_outer: bool,
    },
    /// Settle the left side of an element-wise assignment that is not a plain
    /// variable (`@a.values »+=» 1`, `$c.a X= 5`) as the containers it denotes,
    /// before the operator reads them. Stack: `[left] → [targets]`. `hyper`
    /// keeps an `Array` or a `Hash` as the structure a hyper operator descends
    /// into; `X`/`Z` get a flat List of containers.
    // Cost: O(e), e = elements of the left side.
    AssignTargets { hyper: bool },
    /// Store an element-wise assignment's results through the targets
    /// [`Self::AssignTargets`] settled, leaving the expression's value. See
    /// [`ThroughSource`] for the stack each source takes.
    // Cost: O(r), r = leaves of the result.
    AssignThroughTargets(ThroughSource),

    // -- List-associative n-ary MetaOp (X/Z chained: `a X b X c`) --
    // Pops `count` operands off the stack and combines them in a single
    // n-ary cross (X) or zip (Z) so the result is flat n-tuples rather than
    // left-nested pairs.
    /// A chain of one `X` or `Z` meta-operator over three or more operands,
    /// `a X b X c` / `@a Z+ @b Z+ @c`. Stack: `[o1, …, on] → [Seq]`
    /// (`n` = `count`, first operand deepest).
    ///
    /// The compiler flattens the chain (`collect_meta_chain`) so the result
    /// is flat n-tuples or an n-way fold, not left-nested pairs. `X` varies
    /// the last operand fastest; each row is combined by folding the inner
    /// operator left to right (`(1,2) X+ (3,4) X+ (10)` is
    /// `(14 15 15 16)`). A lazy pipe stage is pushed when an operand is
    /// unbounded.
    MetaOpNary {
        meta: crate::compiled_operator::MetaKind,
        op: Symbol,
        count: u32,
    },

    // -- InfixFunc --
    /// An infix call by operator name: a user-declared operator
    /// (`sub infix:<zz>`), a string-bitwise or other operator with no
    /// dedicated opcode, and a list-associative chain whose junction operator
    /// is user-defined. Stack: `[left, r1, …, rn] → [result]` (`n` =
    /// `right_arity`).
    ///
    /// The name is resolved as `infix:<name>`: a lexical `&infix:<name>` is
    /// called directly, a chaining operator with more than two arguments
    /// folds pairwise into a `Bool`, and the rest goes through
    /// `try_user_infix` and `call_infix_fallback`. Operands are compiled as
    /// call arguments, so an `is rw` parameter binds the caller's container.
    /// The `[&name]` spelling (and its `R`/`X`/`Z` forms) does NOT come here:
    /// the parser lowers it to a call on the `&name` term, or to
    /// `cross`/`zip` with `:with(&name)` (#9464).
    InfixFunc {
        /// Constant-pool index of the operator or function name, without
        /// the `infix:<…>` wrapper.
        name_idx: u32,
        /// Number of right-hand operands: 1 normally, more for a
        /// list-associative chain or trailing colonpair adverbs (appended as
        /// named arguments).
        right_arity: u32,
        /// Constant-pool index of the meta modifier `"R"` (swaps the two
        /// arguments), or `None`.
        modifier_idx: Option<u32>,
    },
    /// Stateful scalar flip-flop (ff/fff) with lazily evaluated lhs/rhs bytecode spans.
    FlipFlopExpr {
        lhs_end: u32,
        rhs_end: u32,
        /// The local slot of the operator's own `state` variable: how many
        /// evaluations its current run has lasted, 0 while it is off. The
        /// `StateVarInit` before this op gives each clone of the enclosing
        /// block its own (#23506).
        state_slot: u32,
        exclude_start: bool,
        exclude_end: bool,
        is_fff: bool,
    },

    // -- Exception handling --
    /// Try block layout:
    /// body at [ip+1..catch_start),
    /// catch at [catch_start..control_start),
    /// control at [control_start..body_end).
    TryCatch {
        catch_start: u32,
        control_start: u32,
        body_end: u32,
        /// Source-scope name view for CATCH/CONTROL: `Some(slot)` is visible at
        /// installation, `None` masks a name declared only in a nested body.
        /// Scalar names have both bare and `$` spellings in this table.
        visible_locals: Arc<[(Symbol, Option<u32>)]>,
        /// Whether this CONTROL body can read lexical names reflectively.
        /// A direct-slot handler keeps the existing writeback path.
        reflective_control: bool,
        /// Whether this CATCH body can read lexical names reflectively.
        reflective_catch: bool,
        /// True when CATCH { } is explicitly present — unhandled exceptions
        /// (no `when`/`default` match) must be re-thrown.
        explicit_catch: bool,
        /// True when a matching CATCH handler's value is the value of this
        /// region, as for the special-form `nqp::handle`.
        catch_value: bool,
        /// True when this block's CONTROL handler unconditionally `.resume`s
        /// (e.g. `CONTROL { default { ...; .resume } }`) with no `when`/`succeed`
        /// exit. Such a handler can be run *inline* at a deep `warn` raise site
        /// (see `builtin_warn`) without unwinding the Rust call stack, which is
        /// what enables cross-frame resumable warns. Computed at compile time
        /// from the CONTROL block AST (the runtime cannot see the AST).
        resume_safe: bool,
        /// What this block's CONTROL handler does with a `CX::Take` and a
        /// `CX::Emit`. `take` and `emit` always raise a control exception in
        /// Raku, and a `gather` or `supply` is merely its outermost handler; a
        /// nearer CONTROL block sees it first and can `.resume` it (discarding
        /// the value) or end its block. mutsu hands the value over directly
        /// for speed, and runs the handlers that match at the raise site.
        control_offers: ControlOffers,
        /// True when this try/catch frame is a genuine bare block statement
        /// (`{ ...; CATCH { } }`) from source. Like `BlockScope::is_bare_block`,
        /// such a block is a callframe and contributes an anonymous backtrace
        /// frame while executing inside it.
        is_bare_block: bool,
        /// True only for a genuine `try` block/expression, which *traps*: an
        /// exception no handler matched is swallowed into `$!`. The same opcode
        /// is also emitted as an implicit wrapper around any block or routine
        /// body that merely contains a `CATCH`/`CONTROL` phaser; such a region
        /// does not trap, so `{ die "x"; CONTROL { } }` must propagate.
        traps: bool,
        /// A `try` that is the initializer of a scalar declaration (`my $x = try
        /// %*DYN`): a Failure it caught leaves `Any`, not the Failure.
        decay_failure: bool,
    },

    /// Bracket `[ip+1..body_end)` with a routine-registry save/restore, so a
    /// `sub` declared inside the range stops being callable when the range ends.
    ///
    /// A statement-level `{ ... }` gets this for free from `BlockScope`, but a
    /// block compiled as a *callable* (a closure body) or *inline* (a
    /// value-producing block) has no `BlockScope`, so its declarations used to
    /// outlive it — and, because the EVAL parser's operator pre-seed is built by
    /// walking the whole registry, a leaked `sub infix:<@>` also changed how a
    /// later `EVAL` string *parsed*. Emitted only when the body actually
    /// declares a routine, so the ordinary block call path is unchanged.
    ///
    /// The value the range leaves on the stack is untouched, and the restore
    /// runs on the error path too, so `return`/`die` escaping the body still
    /// unwinds the registry.
    RoutineScope { body_end: u32 },

    /// The early-exit guard of one loop iteration (`Stmt::LoopExitGuard`).
    /// Layout: guarded body at `[ip+1..body_end)`, the NEXT queue at
    /// `[body_end..exit_start)`, the UNDO+LEAVE queue at `[exit_start..end)`.
    ///
    /// The body normally falls through to `end`. When a `next`/`last`/`redo`/
    /// `return` signal unwinds out of it, the VM runs the NEXT queue (only for a
    /// `next` aimed at this loop, per `label`) and then the UNDO+LEAVE queue,
    /// and re-raises the signal for the loop runner. Doing this dynamically is
    /// what reaches a `next` raised inside a closure the body called.
    LoopExitGuard {
        body_end: u32,
        exit_start: u32,
        end: u32,
        label: Option<String>,
    },

    /// Bracket a callable body with a lexical import scope. A use inside a
    /// routine or closure is executed at call time in mutsu, so the registry
    /// changes must be restored when the body returns, including a non-local
    /// return or exception. `region` names the block's import region (file
    /// and line of its first import statement): the open scope carries it
    /// (`ImportScopeSnapshot::region`), and a routine written inside the block
    /// lists it in `CompiledCode::enclosing_import_regions`, so the routine
    /// sees every kind of import the block made, not only the lexical sets.
    ImportScope { body_end: u32, region: Symbol },

    /// Push an anonymous block callframe onto the routine stack. Emitted around a
    /// genuine bare block `{ ... }` that the compiler *inlines* (tail-position
    /// blocks have no `BlockScope`/`TryCatch` boundary to carry the
    /// `is_bare_block` flag), so a backtrace captured while executing inside the
    /// inlined block still shows the block as a frame (Raku callframe semantics).
    /// Paired with `PopBlockFrame` on the normal exit; leaked frames (when the
    /// body throws past the pop) are reclaimed by the enclosing sub/try/block
    /// boundary, which truncates the routine stack to its entry depth.
    PushBlockFrame,
    /// Pop the anonymous block callframe pushed by `PushBlockFrame`.
    PopBlockFrame,

    // -- Error handling --
    /// `die EXPR`, and compiler-generated diagnostics. Stack: `[payload] → …`.
    ///
    /// Pops the exception payload; `die()` with no argument rethrows `$!` when it
    /// is set, else dies with "Died". The error carries a backtrace and records
    /// its resume point. See `user_throw` for when execution can continue. `die`
    /// used as an expression (`$x // die "..."`) compiles to a `CallFunc`, not to
    /// this op.
    /// In a fatal scope (a `try` block's body, or under `use fatal`), the
    /// compiler emits this after each sub or method call whose result is a
    /// value (#18624). It mirrors rakudo's `FATALIZE(Failure:D)`: a Failure
    /// on top of the stack is thrown with its exception, whether or not it
    /// was handled. Anything else stays on the stack untouched. Stack:
    /// `[result] -> [result]`.
    FatalizeCallResult,
    /// In a fatal scope, records in a fresh local slot whether the subscript
    /// index on top of the stack selects several elements, for the
    /// [`Self::FatalizeSlice`] after the subscript. Only for an index whose
    /// spelling does not tell. Stack: `[index] -> [index]`.
    NoteSliceIndex(u32),
    /// Follows a positional subscript in a fatal scope: a slice one of whose
    /// elements is a Failure throws it, as rakudo's `@a[0, 1]` in a `try`
    /// block does, also as the operand of a truth or definedness test
    /// (#23331). The slot is the one a [`Self::NoteSliceIndex`] filled; `None`
    /// when the index is a slice by its spelling. Stack: `[result] ->
    /// [result]`.
    FatalizeSlice(Option<u32>),
    Die {
        /// ADR-0072: emitted for a user `die` *statement* (`Stmt::Die`), which is
        /// in sink position and pushes nothing. Only such a site is eligible for
        /// the inline-CATCH resume path: on `.resume` execution simply falls
        /// through to the next op with the operand stack unchanged. The other
        /// `OpCode::Die` sites are compiler-generated diagnostics, several of
        /// them in *value* position, where resuming would leave their consumer a
        /// value short.
        user_throw: bool,
        /// The payload is the ONE argument of a `die` statement
        /// (`die <x y>`, `die @a`, `die (1, 2)`), not a several-argument list
        /// (`die 1, 2`): a List there is a single value whose message is its
        /// `.Str` (`x y`), where several arguments are each stringified and
        /// concatenated (`12`).
        list_arg: bool,
    },
    /// `fail EXPR`. Stack: `[payload] → …`; the op never falls through.
    ///
    /// Pops the payload (a `Failure` is unwrapped to its exception), builds the
    /// exception with its backtrace, `line` and `file`, and raises it as a `fail`
    /// error, which the enclosing routine turns into a returned `Failure`. `fail`
    /// in expression position compiles to a `CallFunc` instead.
    /// Raise `fail`; the flag says whether its lexical scope has a routine.
    Fail(bool),

    /// A `has`-attribute declaration that reaches runtime (mainline / EVAL'd
    /// source). Registers the attribute onto the class currently being defined,
    /// or throws the boxed `X::Attribute::*` error when not in a class body.
    RuntimeHasDecl(Box<RuntimeHasDeclSpec>),

    // -- Functions --
    /// `return EXPR` inside a routine body. Stack: `[value] → …`; the op never
    /// falls through.
    ///
    /// Pops the return value and raises the return control signal, which the
    /// enclosing routine call catches (stamped with the EVAL-with-context target
    /// when this is such a unit). Outside a routine the compiler emits
    /// [`Self::ReturnFromNonRoutine`] instead, and `return |EXPR` is preceded by
    /// [`Self::NormalizeReturnSlip`]. The one exception to "never falls through":
    /// when `&return` has been lexically rebound to a Sub, that callable is
    /// called with the value, its result pushed, and execution continues.
    Return,
    /// Normalize the `Slip` produced by a `return |EXPR` before the return
    /// signal is raised. A pipe in a return expression is list flattening, not
    /// the first-class Slip value returned by `.Slip` or `slip(...)`: one value
    /// becomes that value and multiple values become a plain List. Keeping
    /// this as a separate opcode lets ordinary Slip-valued returns retain their
    /// identity; an empty Slip remains empty for the caller's context to
    /// handle.
    NormalizeReturnSlip,
    /// Return used outside a routine.
    /// The first `bool` payload is `true` if the op is lexically nested inside
    /// a routine (a closure/block in a sub) — in that case `return` should
    /// perform a non-local return up to the enclosing routine, and only
    /// become an `X::ControlFlow::Return` exception when no enclosing routine
    /// is on the dynamic call stack (out-of-dynamic-scope).
    /// When `false`, the op is at top level with no lexical routine and
    /// throws `X::ControlFlow::Return` directly.
    ///
    /// The second `bool` (only meaningful when the first is `false`) is
    /// ADR-0037 §2.3's dead-routine-context classification: `EVAL ..., context
    /// => $ctx` where `$ctx` names a routine that already exited the dynamic
    /// call stack decides this *eagerly*, at EVAL entry, rather than by
    /// unwinding a real signal — so the `X::ControlFlow::Return` thrown here
    /// still needs `out-of-dynamic-scope` set and rakudo's fuller wording,
    /// exactly like a signal that genuinely escaped every frame.
    ReturnFromNonRoutine(bool, bool),
    /// Register a routine or type declaration: `sub`, `method`, `token`,
    /// `rule`, `proto`, `class`, `role` (and sub hoisting). Stack: `[] → []`.
    ///
    /// The operand indexes `CompiledCode::decl_plans`, a tagged
    /// `CompiledDeclPlanRef` that selects the compile-time plan it registers:
    /// `sub_decl_plans`, `class_decl_plans`, `role_decl_plans`,
    /// `proto_decl_plans` or `token_decl_plans` (or a proto token). A class or
    /// role plan carrying the hoisted trait swallows its registration errors.
    RegisterDecl(u32),
    /// Record the lexical capture of a `method` declared in a nested block of
    /// a package body (`Stmt::NestedMethodCapture`). Stack: `[closure] → []`.
    ///
    /// The operand carries the declaration's per-package-body index and the
    /// routines the enclosing blocks declare (resolved into the capture as
    /// `&name`, see `Stmt::NestedMethodCapture`). The closure
    /// (an anonymous method with the declaration's signature and body) is
    /// only a vehicle for the capture: its env, narrowed to the body's free
    /// variables, is stored under `(current package, index)` for the hoisted
    /// method with the same index to take when the package-body walk installs
    /// it (`class_body_method_decl`).
    CaptureNestedMethodEnv(Box<NestedMethodCaptureSpec>),
    /// Throw the CHECK-time "Undeclared routine" error described by the
    /// operand (`Stmt::UndeclaredRoutine`). Stack: `[] → []`; never falls
    /// through.
    ThrowUndeclaredRoutine(Box<crate::ast::UndeclaredRoutineCall>),
    /// The main unit's BEGIN prologue has finished (`Stmt::BeginPrologueEnd`):
    /// an error raised from here on is a run-time one, which runs the END
    /// phasers. Stack: `[] → []`.
    EndBeginPrologue,
    /// Run the check code queued on the main unit (`Stmt::RunCheckCode`).
    /// Stack: `[] → []`.
    RunCheckCode,
    /// The unit's mainline starts here (`Stmt::MainlineStart`): its END
    /// phasers run from now on. Stack: `[] → []`.
    MainlineStart,
    /// Register an `enum` declaration. Stack: `[] → []`.
    ///
    /// The operand indexes `CompiledCode::stmt_pool` (a `Stmt::EnumDecl`), which
    /// is handed to the runtime `register_enum_decl`. A `my enum`'s name and
    /// values are added to the enclosing block's declared names.
    RegisterEnum(u32),
    /// Install an `our` enum declared inside code in its package, as the
    /// compile-time half of the declaration. Stack: `[] → []`.
    ///
    /// `idx` indexes `CompiledCode::stmt_pool` as for [`OpCode::RegisterEnum`],
    /// `package_idx` the constant holding the package's name. The values it
    /// computes are the ones the declaration's own `RegisterEnum` installs.
    RegisterEnumShell { idx: u32, package_idx: u32 },
    /// `augment class X { ... }`. `site_id` is a compile-time hash of the
    /// declaring package, source line and body (same recipe as
    /// [`OpCode::BeginOnceExpr`]'s), so it identifies this TEXTUAL augment
    /// statement, not a particular call: real Raku elaborates `augment` at
    /// compile time of the enclosing code, once, no matter how many times
    /// that code is later invoked (`sub EXPORT { augment class Any {...} }`
    /// re-augments on every `use`, only mutsu re-running it as an ordinary
    /// runtime statement). `exec_augment_class_op` claims `site_id` in the
    /// `once` store and skips re-applying an already-claimed site instead of
    /// hitting the class's own redeclaration check.
    AugmentClass {
        idx: u32,
        site_id: u64,
        lexical_import_chain: std::sync::Arc<[crate::symbol::Symbol]>,
    },
    /// Register a `subset X of Y where ...`, and the anonymous subset a
    /// `where` clause on a scalar declaration creates (`my Int $x where * > 0`).
    /// Stack: `[] → []`, or `[closure] → []` when `with_closure` or `with_refinement`.
    ///
    /// `idx` indexes `CompiledCode::stmt_pool` (a `Stmt::SubsetDecl`), handed
    /// to the runtime `register_subset_decl`. A subset declared in a class
    /// body is scoped to that class. With `with_closure`, the predicate was
    /// built as a closure at the declaration site (it reads or writes outer
    /// lexicals) and the type check calls it (#10868). With
    /// `with_refinement` the stack carries the predicate as a callable for
    /// `.^refinement` (`with_closure` implies it: one value serves both).
    /// With `keep_target`, push the registered type for its trait applications.
    RegisterSubset {
        idx: u32,
        with_closure: bool,
        with_refinement: bool,
        keep_target: bool,
    },
    /// `react { ... }`. Stack: `[] → []`.
    ///
    /// Runs the body `[ip+1, body_end)` (typically `whenever`s, which register
    /// their taps), then runs the react event loop until every tap is done; a
    /// `done` raised by the body skips straight to draining. The `done` signal
    /// is swallowed here; an error from the loop is wrapped as the react's own
    /// death. Locals the react changed through `env` are copied back afterwards.
    ReactScope { body_end: u32 },
    /// `whenever SUPPLY -> $p { ... }`. Stack: `[supply] → []`, or
    /// `[supply] → [Tap]` when `yields_value` (the `whenever` is the operand of
    /// `do`).
    ///
    /// Taps the supply with the body as its callback (the runtime
    /// `run_whenever_with_value`). The body and each of its `LAST` / `QUIT`
    /// phasers are ordinary closures compiled at this site (#12872): `body_idx`
    /// indexes `CompiledCode::stmt_pool` (an anonymous `Stmt::SubDecl` carrying
    /// the pointy block's full signature — or the body's first placeholder —
    /// and the body without its `LAST`/`QUIT` phasers) and `body_cc_idx` its
    /// compiled form in `closure_compiled_codes`. Inside a `supply { }` block
    /// the block's own lexicals are first promoted to shared cells, so the
    /// callback and the block see one variable.
    WheneverScope {
        body_idx: u32,
        body_cc_idx: u32,
        /// The body's `LAST` and `QUIT` phasers, each its own closure.
        phasers: Box<[WheneverPhaser]>,
        /// Whether this statement is the operand of `do` and therefore leaves
        /// the newly-created Tap on the value stack. A statement-form
        /// `whenever` deliberately sinks that value.
        yields_value: bool,
    },
    /// `use Module ...`. Stack: `[a1, …, an] → []` (`n` = `arg_count`).
    ///
    /// Loads the module on first use and imports its exports into the current
    /// scope (the runtime `use_module_with_tags`). `name_idx` is the
    /// constant-pool index of the module name; `tags_idx` that of an Array of
    /// the `:TAG` strings to import. The popped `use` arguments are handed to the
    /// module's `sub EXPORT`. A `use` with an empty import list compiles to
    /// [`Self::NeedModule`], and a `use` nested in a block is also preloaded at
    /// BEGIN time by [`Self::PreloadModule`].
    UseModule {
        name_idx: u32,
        tags_idx: Option<u32>,
        /// Number of `use`-argument values pushed on the stack immediately
        /// before this op (`use Foo "a", "b"` / `use Foo <a b c>`). Popped by
        /// the VM and handed to the module's `sub EXPORT`, if any.
        arg_count: u16,
        /// For a `use` below the unit's top level, the constant-pool index of
        /// its lexical import set's id (ADR-8751 stage 1): the routines this
        /// import binds are recorded there, for the call sites the block
        /// lexically encloses ([`Self::LexImportCall`]).
        lexical_set_idx: Option<u32>,
        /// The `use` statement's parse site (`Stmt::Use::site`): the import
        /// installs the `sub EXPORT` map the parse recorded under it.
        site: u32,
    },
    /// Prefix of the [`Self::CallFunc`] at `ip + 1`, emitted for a bareword
    /// call lexically inside a block that `use`s a module (ADR-8751 stage 1).
    /// `chain_idx` indexes `CompiledCode::lexical_import_chains`: the import
    /// sets of the enclosing `use`-blocks, innermost first. When one of them
    /// binds the callee's name, this op makes the call through that binding
    /// (the import wins over the importing unit's own routine of the name)
    /// and skips the `CallFunc`; otherwise it falls through to it. Stack: as
    /// the `CallFunc`.
    LexImportCall { chain_idx: u32 },
    /// The binding source of the declaration a block-scoped `use` makes for
    /// an exported `our` variable (`Compiler::bind_block_imported_vars`,
    /// ADR-8751): module `module_idx`'s export `name_idx` (its declaration
    /// spelling, `x` / `@a`): the module's own container (a scalar's
    /// `ContainerRef` cell, an array or hash itself), pushed raw so the
    /// declaration binds it with no by-name source alias. Stack:
    /// `[] → [container]`.
    GetImportedVar { module_idx: u32, name_idx: u32 },
    /// The bind source of a block's declaration of a name a `sub EXPORT`
    /// hook returns under a literal key (`Compiler::bind_block_imported_vars`,
    /// ADR-8751): the value the hook returned for key `name_idx` (`x` for
    /// `'$x'`, `@a`, the term key of a sigilless one), which the `use`'s
    /// import stored in lexical import set `set_idx` (the set id constant).
    /// `Any` when the hook did not return the key. Stack: `[] → [value]`.
    GetHookExport { set_idx: u32, name_idx: u32 },
    /// Prefix of the binary [`Self::InfixFunc`] at `ip + 1` (one right
    /// operand, no meta-operator) inside a block that `use`s a module
    /// (ADR-8751 stage 2): as [`Self::LexImportCall`], for an operator.
    /// `name_idx` is the constant `infix:<op>`, the name the import binds.
    /// On a hit the bound routine gets both operands and the `InfixFunc` is
    /// skipped. Stack: as the `InfixFunc`.
    LexImportInfix { chain_idx: u32, name_idx: u32 },
    /// Prefix of a [`Self::Reduction`] or [`Self::HyperOp`] at `ip + 1` over a
    /// user operator, inside a block that `use`s a module (ADR-8751 stage 2):
    /// as [`Self::LexImportInfix`]. When one of the chain's import sets binds
    /// `name_idx` (the constant `infix:<op>`), the reduction folds with, or
    /// the hyper applies, the bound routine instead of resolving the
    /// operator by name, and the op at `ip + 1` is skipped. Stack: as that op.
    LexImportMeta { chain_idx: u32, name_idx: u32 },
    /// Prefix of an op at `ip + 1` that applies the built-in operator
    /// `name_idx` (the constant `infix:<+>`): its own opcode (`Add`), a
    /// compound assignment, a reduction or a hyper, inside a block that
    /// `use`s a module (ADR-8751 stage 2). When one of the chain's import sets
    /// binds the operator's user candidates, the op at `ip + 1` runs with them
    /// in scope: a candidate that accepts the operands answers, and the
    /// built-in answers the rest. Otherwise the op runs as it is. Stack: as
    /// that op.
    LexImportBuiltinOp { chain_idx: u32, name_idx: u32 },
    /// `import Module :TAGS`: import the exports of an already-loaded module.
    /// Stack: `[] → []`. Operands as [`Self::UseModule`]; runs the runtime
    /// `import_module`.
    /// `names_only` marks `import M ARGS` without a tag, which imports
    /// nothing from a module that has to exist.
    ImportModule {
        name_idx: u32,
        tags_idx: Option<u32>,
        names_only: bool,
    },
    /// `no Module` / `no pragma`. Stack: `[] → []`. The operand is the
    /// constant-pool index of the name; the runtime `no_module` switches a
    /// pragma off or unimports a module.
    NoModule(u32),
    /// `need Module;` — load module without importing exports.
    NeedModule(u32),
    /// BEGIN-time preload of a module `use`d inside a nested block.
    ///
    /// Raku performs `use` at BEGIN time, so the packages a module installs are
    /// visible to *every* statement of the compunit, including the ones that run
    /// before the block holding the `use` is ever entered. mutsu's `UseModule` is
    /// a runtime op, so the compiler additionally emits one of these at the head
    /// of the unit for each nested `use` (see `Compiler::emit_begin_preloads`).
    /// It performs only the *load* half — the lexical import stays at the `use`'s
    /// own run position, where Raku scopes it. A load failure is swallowed: the
    /// in-position `UseModule` reports it if control ever reaches it, so a
    /// never-run block referring to an absent module stays as non-fatal as it is
    /// today.
    PreloadModule(u32),
    /// `use lib EXPR`. Stack: `[paths] → []`.
    ///
    /// Pops one path, or an Array/Seq/Slip of paths, and prepends each to the
    /// module search path: an `inst#` spec becomes a
    /// `CompUnit::Repository::Installation`, anything else a
    /// `CompUnit::Repository::FileSystem`, chained in front of `$*REPO`. An empty
    /// string throws `X::LibEmpty`; a path already at the front is skipped. A bare
    /// `use lib` compiles to nothing.
    UseLibPath,

    // -- Type checking --
    /// Check that the value on top of stack matches the given type constraint.
    /// First u32 is a constant index for the type name string.
    /// Optional second u32 is a constant index for the variable name (for error messages).
    /// The `bool` is whether the declaration wrote an explicit initializer
    /// expression (even one that evaluates to Nil at runtime, e.g. `my Int:D
    /// $i = f()` where `f` returns `Nil`) rather than omitting one entirely
    /// (`my Int:D $i;`): a `:D` constraint sees a runtime-Nil value either
    /// way, but only the latter is `X::Syntax::Variable::MissingInitializer`
    /// — the former is a genuine (failing) assignment, `X::TypeCheck::Assignment`.
    /// The second `bool` marks a constraint whose smiley was added by an
    /// active `use variables :D/:U` rather than written in the source, which
    /// rakudo's `X::Syntax::Variable::MissingInitializer` reports as
    /// `implicit` (`":D by pragma"`).
    /// The third `bool` lets a `Nil` pass unchecked: the declaration has an
    /// `is default` trait, which replaces it with the default after the store.
    TypeCheck(u32, Option<u32>, bool, bool, bool),

    /// Like TypeCheck, but for `:=` binds to a typed scalar. On a type
    /// mismatch this raises X::TypeCheck::Binding (e.g. `my Str $x := 3`)
    /// instead of X::TypeCheck::Assignment. First u32 is the type name
    /// constant index; optional second u32 is the variable name index.
    TypeCheckBind(u32, Option<u32>),
    /// Check a pointy-block parameter at binding time, reporting its name.
    TypeCheckParam(u32, Option<u32>),

    /// Set a pragma value. Pops the value from the stack.
    /// The u32 is a constant index for the pragma name.
    SetPragma(u32),

    /// `use trace`: write the string constant at the given index to the
    /// process's stderr. Like rakudo's `writefh(getstderr, ..)` this goes to the
    /// real standard error stream, not through the `$*ERR` dynamic variable, so
    /// a program that rebinds `$*ERR` does not capture it.
    Trace(u32),

    /// `MVM_COVERAGE_LOG`: append the record at the given constant index
    /// (`HIT  <file>  <line>`) to the coverage log. Emitted for a statement's
    /// line marker only when the variable is set at process start
    /// (`crate::coverage_log`), so an ordinary compile has none.
    CoverageHit(u32),

    /// ADR-19959 §7.2: publish the container of local `slot`, a variable code
    /// a slang action compiled at parse time names, as the latest one of the
    /// declaration `(constants[file_idx], from)` (`crate::outer_frame_vars`).
    /// Emitted after that declaration only; the slot is promoted to a shared
    /// cell first, so the minted code and this frame share the variable.
    PublishOuterVar { slot: u32, file_idx: u32, from: u32 },

    /// State variable initialization.
    /// slot = local slot index, key = the interned unique state key (a
    /// `Symbol`, so precompiled code maps it through its symbol table).
    /// Pops init value from stack.
    /// If state_vars has key: set `locals[slot]` = stored value (discard init).
    /// If not: set `locals[slot]` = init value, store in state_vars.
    StateVarInit(u32, crate::symbol::Symbol),
    /// Guard for state variable initialization.
    /// Check if state key (arg 0, an interned `Symbol` like `StateVarInit`)
    /// exists. If yes: push stored value and jump to the absolute instruction
    /// offset (arg 1). If no: fall through so the RHS initializer can be
    /// compiled next.
    StateVarInitGuard(crate::symbol::Symbol, u32),
    /// Mark whether a declared variable should report `.VAR.dynamic` true.
    SetVarDynamic {
        name_idx: u32,
        dynamic: bool,
        /// The local slot of an ordinary `my` declaration, when it has one.
        /// The VM resets this slot before evaluating the initializer so a
        /// failed initializer cannot leave the previous loop iteration's
        /// value visible through the fresh declaration.
        local_slot: Option<u32>,
        /// How the binding is prepared before its initializer runs.
        reset: DeclReset,
        /// The declaration's own type-constraint registration (`SetVarType*`)
        /// immediately follows this op and overwrites the name's constraint
        /// metadata, so the stale-constraint clear this op otherwise performs
        /// is skipped: clearing an entry only to re-insert it on the next op
        /// cost a remove plus an insert per execution of a typed `my` (#11467).
        type_follows: bool,
        /// `:=` binds the initializer's container. Its pre-initializer value
        /// must not be replaced with a type-object seed.
        bind_declaration: bool,
        /// The name is bound, in the enclosing scope, only by name in env (an
        /// enclosing `for`'s single loop parameter has no slot), so the
        /// shadowed value is recoverable only from env: the loop-exit
        /// restore must record it although no slot is coherent with it.
        shadows_by_name: bool,
    },
    /// Register a variable declared `is export`, after its value has been
    /// stored. Stack: `[] → []`. `name_idx` is the constant-pool index of the
    /// variable name, and `tags_idx` that of an Array of export tags (`None`
    /// means `DEFAULT`). Runs `register_exported_var` for the current package.
    RegisterVarExport {
        name_idx: u32,
        tags_idx: Option<u32>,
        /// A `$`-scalar: recorded without its sigil, but published in an
        /// `EXPORT::` stash under `$name`, as rakudo does.
        scalar: bool,
    },
    /// Publish an `our` variable declared directly inside an
    /// `EXPORT::<tag>` package (`package EXPORT::DEFAULT { our &f = ... }`)
    /// as one of the loading module's exports, after its value has been
    /// stored. Stack: `[] → []`. `name_idx` is the constant-pool index of the
    /// declared (unqualified) name. A no-op unless the runtime package is an
    /// export stash.
    PublishExportStashVar { name_idx: u32 },
    /// Before an untyped `our @a = EXPR` or `our %h = EXPR` duplicates its
    /// initializer for the local slot and the package store. A `Seq` is taken
    /// over (consumed) into one that both stores can read. For `@`, a raw lazy
    /// list becomes its `@`-array-flagged form, so both stores hold the
    /// SAME lazy list (one generation cache) and a generator that reads the
    /// array it builds sees the very list the importer indexes (#17035).
    /// Stack: `[v] → [v']`. `name_idx` is the declared name's constant.
    ShareLazyArrayInit { name_idx: u32 },
    /// Apply a custom variable trait via `trait_mod:<is>`.
    /// When `has_arg` is true, pops trait argument value from stack.
    /// `slot` is the compile-time-baked local slot of the declared variable
    /// (§1.5; scope-correct under shadow slots). `None` for env-only
    /// expression-position declarations, which have no local slot to bake.
    /// With `raw_init`, it also takes the declaration's initializer as written,
    /// which `StashVarDeclInit { keep_raw: true }` left just below the trait
    /// argument (or on top, without one).
    ApplyVarTrait {
        name_idx: u32,
        trait_name_idx: u32,
        has_arg: bool,
        slot: Option<u32>,
        raw_init: bool,
        /// The declarator, which a handler reads as `$*SCOPE`.
        scope: VarDeclScope,
    },

    /// A control step around a lifted variable-trait application (ADR-12131):
    /// the declaration site, a phaser replay or the seed stash/restore.
    /// Stack: `[] → []`, except `SeedStash` (`[] → [value]`) and
    /// `SeedRestore` (`[value] → []`). `slot` is as for `ApplyVarTrait`.
    VarTraitCtl {
        name_idx: u32,
        ctl: VarTraitCtl,
        slot: Option<u32>,
    },

    /// Get a variable from the caller's scope ($CALLER::varname).
    /// name_idx = constant index for the bare variable name (without CALLER:: prefix).
    /// depth = number of CALLER:: levels (1 for $CALLER::x, 2 for $CALLER::CALLER::x).
    GetCallerVar { name_idx: u32, depth: u32 },

    /// Get a variable through `$CALLERS::` — the "any caller scope" twin of
    /// [`GetCallerVar`](Self::GetCallerVar). A `$*`-twigil dynamic name cascades outward through the
    /// whole caller chain (`cascade = true`); a plain name resolves to the exact
    /// frame at `depth`, identical to `GetCallerVar` (`cascade = false`).
    GetCallersVar {
        name_idx: u32,
        depth: u32,
        cascade: bool,
    },

    /// Set a variable in the caller's scope ($CALLER::varname = value).
    /// `callers`: the `CALLERS::` store, which takes any lexical the frame at
    /// `depth` sees and a `*` name of any caller.
    SetCallerVar {
        name_idx: u32,
        depth: u32,
        callers: bool,
    },

    /// The value a `GetCallerVar` or `GetCallersVar` of the same operands just
    /// read, exchanged for the container of the variable that holds it:
    /// `my $q := CALLER::<$x>`. A value that no variable of that frame holds
    /// stays as it is. Stack: `[value] → [container]`.
    CallerVarCell {
        name_idx: u32,
        depth: u32,
        /// A frame further out answers for one without the name.
        outward: bool,
    },

    /// Get a variable from an outer lexical scope ($OUTER::varname).
    /// `depth` indicates how many OUTER:: prefixes (1 = $OUTER::x, 2 = $OUTER::OUTER::x).
    /// `slot` is the emit-point local slot of the binding visible `depth` lexical
    /// scopes out (resolved by walking the compiler's `local_scopes` shadow
    /// records; §1.3 S14). `None` = the name is not a local binding there (it
    /// crosses a frame boundary, or is first declared deeper than the target
    /// scope). Read only under `MUTSU_SHADOW_SLOTS`: with shadow slots a name
    /// occupies several `locals` slots and the runtime's position search always
    /// picks the outermost, wrong for any depth short of the outermost binding.
    GetOuterVar {
        name_idx: u32,
        depth: u32,
        slot: Option<u32>,
    },

    /// Get a caller-frame lexical when the `CALLER::` site sits inside an
    /// *immediate* block (a bare block / `if` / `for` / `while` body, run in
    /// place). Such a block's dynamic caller IS its lexical parent, so `CALLER::`
    /// there resolves lexically — exactly like [`GetOuterVar`](Self::GetOuterVar) — rather than
    /// against the runtime call stack (which the block never pushed a frame onto).
    /// Unlike `GetOuterVar` it still enforces the `CALLER::` dynamic-ness contract:
    /// a binding present in the target scope but not declared `is dynamic` throws
    /// X::Caller::NotDynamic (raku: `if 1 { $CALLER::nd }` on a plain lexical). The
    /// compiler only emits this when the target scope DECLARES the name (a
    /// not-declared `CALLER::` is a quiet Nil constant, same as `OUTER::`).
    GetCallerOuterVar {
        name_idx: u32,
        depth: u32,
        slot: Option<u32>,
    },

    /// Read a binding of an enclosing compilation frame through `OUTER::` past
    /// a shadowing declaration (#10827): `sub s { my $x; $OUTER::x }`. The
    /// binding's shared cell travels in the env under the constant `key_idx`
    /// (`__mutsu_outer::<scope>:<name>`), installed by the declaring frame's
    /// [`BoxOuterRef`](Self::BoxOuterRef). Without one (a body run on a path that
    /// never executed that op) the read falls back to
    /// [`GetOuterVar`](Self::GetOuterVar)'s resolution of `name_idx` at `depth`.
    GetOuterCapture {
        key_idx: u32,
        name_idx: u32,
        depth: u32,
    },

    /// Share the binding in `slot` with code that reaches it through a
    /// shadowed `OUTER::` (#10827): make the slot hold a container cell (a
    /// binding cell when a write through `OUTER::` or this frame rebinds it,
    /// ADR-0097 §14), and publish that cell in the env under the constant
    /// `key_idx` -- where a write past the shadow finds it, and where the
    /// closure or sub created next captures it. Emitted after a declaration
    /// the unit writes through `OUTER::`, at an in-frame write site, and before
    /// the creation of a nested body that reaches the binding. `visible` says the slot is
    /// the binding the plain name denotes at this point, whose env entry then
    /// takes the cell too (the env/slot invariant of ADR-0097 §15).
    BoxOuterRef {
        slot: u32,
        key_idx: u32,
        rebinds: bool,
        visible: bool,
        /// `Some` right after a declaration whose scope opened with
        /// [`ShareLaterDecl`](Self::ShareLaterDecl): whether the declaration
        /// has an initializer, which replaces what was stored ahead of it.
        ahead: Option<bool>,
    },

    /// At a scope's entry, publish an empty container under the constant (an
    /// `OUTER::` key) for a variable the scope declares further down, so that
    /// `{ OUTER::<$x> = 5 }; my $x` stores into the variable (#23567). A `$`
    /// variable holds the type object `type_idx` names.
    /// `name_idx`: the variable's own name, published too when a sub of the
    /// scope can use the variable before its declaration runs.
    /// `rebinds`: a `$OUTER::x := ...` may name it, as in `BoxOuterRef`.
    ShareLaterDecl {
        key_idx: u32,
        type_idx: u32,
        name_idx: Option<u32>,
        rebinds: bool,
    },

    /// Indirect type lookup: pop string from stack, resolve to Package value.
    IndirectTypeLookup,

    /// Indirect code lookup: pop package string from stack, resolve &name in that package context.
    IndirectCodeLookup(u32),

    /// Symbolic variable dereference: pop name string from stack, look up variable by sigil+name.
    /// `sigil_idx` indexes the constant pool for the sigil string ("$", "@", or "%").
    /// `scopes_idx` indexes [`CompiledCode::lex_scopes`] for the lexical scope chain
    /// visible at this site, which the popped name needs when it turns out to spell
    /// an `OUTER::` / `OUTERS::` lookup.
    SymbolicDeref { sigil_idx: u32, scopes_idx: u32 },

    /// Symbolic variable dereference store: pop value and name from stack, store value into variable.
    /// The u32 indexes the constant pool for the sigil string ("$", "@", or "%").
    SymbolicDerefStore(u32),

    /// Indirect type lookup store: pop value and name from stack, store value into variable by name.
    IndirectTypeLookupStore,

    /// Bind through a run-time name (`Expr::IndirectSymbolBind`): pop the name,
    /// then the bind value, and bind the name's last segment in the stash of
    /// the package its leading segments name. The u32 indexes the sigil
    /// constant ("" for the `::(...)` type form).
    IndirectSymbolBind(u32),

    /// Save current variable value for `let`/`temp` scope management.
    /// `is_temp`: true for `temp` (always restore), false for `let` (restore on failure only).
    LetSave {
        name_idx: u32,
        is_temp: bool,
        /// Compiler-baked local slot for the saved variable (§1.4/§1.5): the
        /// scope-exit restore writes `locals[slot]` directly instead of resolving
        /// the name via `find_local_slot` (position = OUTER slot, wrong for a live
        /// inner shadow). `None` for a non-local target (falls back to by-name).
        slot: Option<u32>,
    },

    /// Save one ELEMENT for `let`/`temp` (`temp @a[i]`, `temp $t[1]<k>[1]`).
    /// Stack: `[container, key] -> [pending]`. Records what `container[key]`
    /// holds, to be written back into that element in place at scope exit, and
    /// pushes `False`. When `container` is not an Array/Hash yet (the
    /// temporizing assignment is what vivifies the path, `temp $t[1]<k>[1] = 3`
    /// on an empty `$t`) it records nothing and pushes `True`: the compiler then
    /// re-evaluates the container after the assignment and saves the element
    /// with [`OpCode::LetSaveElemVivified`].
    /// `is_positional`: `[...]` rather than `{...}` / `<...>`.
    LetSaveElem { is_temp: bool, is_positional: bool },
    /// Second half of a [`OpCode::LetSaveElem`] that found no container: the
    /// assignment has vivified the path, so save the element as holding `Any`.
    /// Stack: `[container, key] -> []`.
    LetSaveElemVivified { is_temp: bool, is_positional: bool },

    /// Block with `let` scope management. Executes body, then decides from the
    /// block's own value whether to restore the `let` saves (the block failed)
    /// or discard them (it succeeded).
    ///
    /// Where that value is read from depends on the source position, because
    /// the two block lowerings leave it in different places:
    ///
    /// - `value_on_stack: false` — statement position. The body's last
    ///   statement was compiled through `compile_last_stmt_as_topic`, so the
    ///   value is in the topic (`$_`) and the stack is balanced.
    /// - `value_on_stack: true` — value position (`do { ... }`). The body
    ///   leaves its value on the value stack for the enclosing expression to
    ///   consume, so the success test peeks the stack top instead. Routing it
    ///   through the topic here would clobber `$_` for the enclosing scope,
    ///   which a `do { ... }` must not do.
    LetBlock { body_end: u32, value_on_stack: bool },
}

#[cfg(test)]
mod opcode_size_guard {
    use super::*;
    #[test]
    fn opcode_stays_small() {
        // Every instruction in a `Vec<OpCode>` is padded to the widest variant,
        // so one fat variant taxes the fetch/decode cache locality of ALL code.
        // `ForLoop` used to hold its 21-field spec inline (192 bytes); boxing it
        // brought `OpCode` to 48 bytes (current widest: `SmartMatchExpr`, `Subst`).
        //
        // If this assert fails because you added/widened a variant: do NOT just
        // bump the limit. First try to keep `OpCode` at the current size —
        // `Box` the payload (like `ForLoop(Box<ForLoopSpec>)`), move strings to
        // the constant pool as `u32` indices, or pack flags. Raise the limit
        // only when none of those work, and record the reasoning in
        // docs/opcode-design-review.md.
        let sz = std::mem::size_of::<OpCode>();
        assert!(sz <= 48, "size_of::<OpCode>() = {sz}, expected <= 48");
    }
}

#[cfg(test)]
mod const_pool_dedup {
    use super::*;

    #[test]
    fn equal_scalars_share_a_slot() {
        let mut code = CompiledCode::new();
        let a = code.add_constant(Value::int(42));
        let b = code.add_constant(Value::int(42));
        let s1 = code.add_constant(Value::str("elems".to_string()));
        let s2 = code.add_constant(Value::str("elems".to_string()));
        let other = code.add_constant(Value::int(7));
        assert_eq!(a, b, "the same Int shares one slot");
        assert_eq!(s1, s2, "the same Str shares one slot");
        assert_ne!(a, other);
        assert_eq!(code.constants.len(), 3, "42, \"elems\", 7");
    }

    #[test]
    fn distinct_num_bit_patterns_keep_distinct_slots() {
        let mut code = CompiledCode::new();
        let pos = code.add_constant(Value::num(0.0));
        let neg = code.add_constant(Value::num(-0.0));
        // 0.0 == -0.0 numerically, but they are distinguishable values
        // (1/0.0 vs 1/-0.0), so the pool must not merge them.
        assert_ne!(pos, neg);
    }

    #[test]
    fn identity_bearing_values_are_never_shared() {
        let mut code = CompiledCode::new();
        // Containers have an observable identity (`=:=`), so two equal-looking
        // ones must keep their own slots.
        let a = code.add_constant(Value::array(vec![Value::int(1)]));
        let b = code.add_constant(Value::array(vec![Value::int(1)]));
        assert_ne!(a, b);
    }

    #[test]
    fn finalizing_drops_the_dedup_index() {
        let mut code = CompiledCode::new();
        code.add_constant(Value::int(1));
        assert!(!code.const_index.is_empty());
        code.compute_needs_env_sync();
        assert!(
            code.const_index.is_empty(),
            "the index is compile-time scaffolding"
        );
    }

    #[test]
    fn const_sym_agrees_with_intern_whether_or_not_the_chunk_finalized() {
        let mut code = CompiledCode::new();
        let a = code.add_constant(Value::str("fib".to_string()));
        let b = code.add_constant(Value::str("$n".to_string()));

        // Before finalize the table is empty, so `const_sym` falls back to
        // interning directly -- a hand-built chunk must still resolve.
        assert!(code.const_syms.is_empty());
        assert_eq!(code.const_sym(a), crate::sym!("fib"));
        assert_eq!(code.const_sym(b), crate::sym!("$n"));

        // After finalize the same answers come out of the eager table.
        code.compute_needs_env_sync();
        assert_eq!(code.const_syms.len(), code.constants.len());
        assert_eq!(code.const_sym(a), crate::sym!("fib"));
        assert_eq!(code.const_sym(b), crate::sym!("$n"));

        // A constant appended after finalize extends the table rather than
        // falling off its end, so a runtime-patched chunk keeps the memo.
        let c = code.add_constant(Value::str("late".to_string()));
        assert_eq!(code.const_syms.len(), code.constants.len());
        assert_eq!(code.const_syms[c as usize], Some(crate::sym!("late")));
        assert_eq!(code.const_sym(c), crate::sym!("late"));

        // A chunk that never finalized has no table to extend, and still
        // resolves through the intern fallback.
        let mut fresh = CompiledCode::new();
        let f = fresh.add_constant(Value::str("unfinalized".to_string()));
        assert!(fresh.const_syms.is_empty());
        assert_eq!(fresh.const_sym(f), crate::sym!("unfinalized"));
    }

    #[test]
    fn finalize_leaves_non_string_constant_slots_unresolved() {
        let mut code = CompiledCode::new();
        let n = code.add_constant(Value::int(7));
        let s = code.add_constant(Value::str("name".to_string()));
        code.compute_needs_env_sync();
        // `const_sym` is only ever called on a name slot; a non-string slot
        // stays `None` so it keeps falling through to the assertion rather than
        // handing out a bogus symbol.
        assert_eq!(code.const_syms[n as usize], None);
        assert_eq!(code.const_syms[s as usize], Some(crate::sym!("name")));
    }

    #[test]
    fn env_consumers_publish_only_their_selected_slots() {
        let mut code = CompiledCode::new();
        code.locals.push("x".to_string());
        code.locals.push("slot_only".to_string());
        let mut gather_body = CompiledCode::new();
        // `free_var_parent_slots` is built by mapping over `free_var_syms`
        // (`add_closure_code_baked`), so the two are index-aligned and the same
        // length. Seed both: the slot alone is a state no compiler run produces,
        // and the consumer-slot fold walks the syms to reach it.
        gather_body.free_var_syms.push(crate::sym!("x"));
        gather_body.free_var_parent_slots.push(Some(0));
        code.closure_compiled_codes
            .push(std::sync::Arc::new(gather_body));
        code.ops
            .push(OpCode::MakeGather(0, Some(0), GatherMode::Seq));
        code.compute_needs_env_sync();

        assert_eq!(code.env_consumer_slots.gather, vec![true, false]);
        assert!(code.env_consumer_slots.for_loop.is_empty());
        assert!(code.env_consumer_slots.block_scope.is_empty());
        assert!(code.env_consumer_slots.block_local_scope.is_empty());
        assert_eq!(code.needs_env_sync, vec![true, false]);
    }

    #[test]
    fn block_scope_does_not_force_unrelated_slots_into_env_sync() {
        let mut code = CompiledCode::new();
        code.locals.push("inside".to_string());
        code.locals.push("unrelated".to_string());
        code.ops.push(OpCode::BlockScope {
            pre_end: 1,
            enter_end: 1,
            body_end: 3,
            keep_start: 3,
            undo_start: 3,
            post_start: 3,
            end: 3,
            is_bare_block: true,
            decont_result: false,
        });
        code.ops.push(OpCode::LoadNil);
        code.ops.push(OpCode::SetLocalDecl {
            slot: 0,
            explicit_init: true,
            typechecked: false,
        });
        code.compute_needs_env_sync();

        assert_eq!(code.env_consumer_slots.block_scope, vec![true, false]);
        assert_eq!(code.needs_env_sync, vec![true, false]);
    }
}

/// A compiled chunk of bytecode.
#[derive(Debug, Clone, Default, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct EnvConsumerSlots {
    pub for_loop: Vec<bool>,
    pub block_scope: Vec<bool>,
    pub block_local_scope: Vec<bool>,
    pub gather: Vec<bool>,
    /// The indices of the `true` entries of [`Self::gather`], in slot order:
    /// the only slots of this chunk a `gather` body can reach by name, so the
    /// only ones an `eager` force has to reconcile afterwards.
    pub gather_list: Vec<u32>,
    /// Slots read/written (by name or by local index) inside a `package`/
    /// `module`/`class`-via-`Stmt::Package` body (`OpCode::PackageScope`).
    /// `exec_package_scope_op` reconciles its outer scope through `env`
    /// exactly the way `BlockScope`/`BlockLocalScope` do (see its own
    /// `restored_env` bookkeeping), but this case was missing from the
    /// pre-ADR-0018 fold entirely — a plain scalar referenced ONLY inside such
    /// a body defaulted to `needs_env_sync = false`, so its per-store env
    /// mirror was skipped and `exec_package_scope_op`'s restore read a stale
    /// decl-seed placeholder out of `env` instead of the slot's live value
    /// (`todo/tickets/package-block-resets-an-outer-lexical-declared-before-any-env-flush.md`).
    pub package_scope: Vec<bool>,
    /// Per `OpCode::PackageScope` (its `slots_idx`): the slots that one body
    /// reads or writes by name or by index, plus their same-named peers, in
    /// slot order. Those are the only slots its exit saves, restores and
    /// re-syncs from `env`, so the op does not scale with the frame's locals
    /// (#9171).
    pub package_scope_lists: Vec<Vec<u32>>,
}

/// A declaration-time expression lowered to its own bytecode chunk (ADR-0019 C5).
///
/// A computed routine name (`sub ::($name) {...}`) and a custom trait's argument
/// (`is native(LIB)`, `is symbol('foo')`, `is nonesuch($x)`) are ordinary
/// expressions that have to run when the declaration registers. They used to be
/// handed to the runtime as an `Expr` and compiled on demand at every
/// registration; the compiler now lowers them once, and registration runs the
/// chunk through the VM's normal re-entrant bytecode entry.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledDeclExpr {
    pub code: Arc<CompiledCode>,
    pub fns: Arc<CompiledFns>,
    /// An attribute default that may read the object's attributes through
    /// `$!x`/`$.x` (`compiler::decl_plan::attr_ref_scan`); `false` lets the
    /// default run without binding them. `true` for every other chunk.
    pub reads_attributes: bool,
}

impl CompiledDeclExpr {
    /// Whether the chunk is an expression that declares nothing and assigns
    /// no variable: the scope a carrier block opens around it would have
    /// nothing to undo.
    // Cost: O(1).
    #[inline]
    pub fn opens_no_scope(&self) -> bool {
        let code = &*self.code;
        code.locals.is_empty()
            && code.stmt_pool.is_empty()
            && code.sub_decl_plans.is_empty()
            && code.my_declared_sym.is_empty()
            && code.state_locals.is_empty()
            && code.free_var_writes.is_empty()
            && code.free_var_container_writes.is_empty()
            && !code.needs_reflective_capture
            && self.fns.is_empty()
    }

    /// Whether the chunk is one expression of built-in operators over
    /// constants and plain `$` variables (`$x + 1`). Such a chunk has no jump,
    /// no slot and no call, so it can run on the stack of the frame that asks
    /// for its value. The tail `SetTopic` of a chunk that has one is not part
    /// of the expression.
    // Cost: O(n), n = the chunk's ops.
    pub fn is_operator_expression(&self) -> bool {
        let code = &*self.code;
        let ops = match code.ops.as_slice() {
            [ops @ .., OpCode::SetTopic] => ops,
            ops => ops,
        };
        self.opens_no_scope()
            && !ops.is_empty()
            && ops.iter().all(|op| match op {
                OpCode::GetGlobal(name_idx, _) => code.const_sym(*name_idx).with_str(|name| {
                    name.starts_with(char::is_alphabetic) && !name.contains(':') && name != "self"
                }),
                OpCode::Index { .. }
                | OpCode::IndexInvocantRef { .. }
                | OpCode::IndexAutovivifyLazyTerminal { .. }
                | OpCode::ReadonlyParamCell
                | OpCode::ReadonlyParamLocal(_) => false,
                op => crate::light_closure_shape::LightClosureShape::op_is_pure(op),
            })
    }

    /// The CORE term keyword (`True`, `False`, `Nil`, ...) this chunk is, and
    /// the constant it folds to, when the whole chunk is that one
    /// `OpCode::GetShadowableTerm`: what a compunit that imported through a
    /// `sub EXPORT` hook compiles `has Bool $.x = False` to (#9047). Whether
    /// the constant is the answer is the caller's question: it is unless a
    /// hook installed the name (`Interpreter::decl_arg_constant`).
    // Cost: O(1).
    pub fn shadowable_term(&self) -> Option<(crate::symbol::Symbol, &Value)> {
        match self.code.ops.as_slice() {
            [
                OpCode::GetShadowableTerm {
                    name_idx,
                    fallback_idx,
                },
            ] => Some((
                self.code.const_sym(*name_idx),
                self.code.constants.get(*fallback_idx as usize)?,
            )),
            _ => None,
        }
    }

    /// The bare word this chunk is, when the whole chunk is that one
    /// `OpCode::GetBareWord` (and the statement tail's `SetTopic`) (`has Int:D $.a = Int` compiles its default to
    /// it). Whether the word names a type is the caller's question.
    // Cost: O(1).
    pub fn bare_word(&self) -> Option<crate::symbol::Symbol> {
        match self.code.ops.as_slice() {
            [OpCode::GetBareWord(idx, _)] | [OpCode::GetBareWord(idx, _), OpCode::SetTopic] => {
                Some(self.code.const_sym(*idx))
            }
            _ => None,
        }
    }
}

/// The argument of a declaration trait.
///
/// `Literal` and `Compiled` are the ADR-0019 plan path: a constant argument
/// (`is symbol('foo')`) is already a value and needs no chunk at all, everything
/// else runs as bytecode. `Ast` remains for the declaration kinds whose
/// registration still walks a source declaration (the prelude's
/// forward-declaration pass and the class/role method walkers, migrated in
/// phase D); it is the existing fallback narrowed to those callers, not a new one.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum DeclTraitArg {
    Literal(Value),
    Compiled(CompiledDeclExpr),
    Ast(#[bincode(with_serde)] Box<Expr>),
}

impl DeclTraitArg {
    /// The argument's value when it is a compile-time constant. Declaration
    /// machinery that only needs a literal (the `EXPORTHOW::DECLARE` keyword)
    /// reads it without running anything.
    pub fn literal(&self) -> Option<std::borrow::Cow<'_, Value>> {
        match self {
            DeclTraitArg::Literal(value) => Some(std::borrow::Cow::Borrowed(value)),
            DeclTraitArg::Ast(expr) => match &**expr {
                Expr::Literal(value) => Some(std::borrow::Cow::Owned(value.to_value())),
                _ => None,
            },
            DeclTraitArg::Compiled(_) => None,
        }
    }

    /// Reconstruct an `Expr` from the argument. An escape valve for the few
    /// remaining consumers that store an `Expr` rather than evaluating it
    /// immediately (the role attribute-default registry tables, ADR-0019
    /// D2c-3) — never called on a `Compiled` chunk, since nothing on those
    /// still-AST-walking paths produces one.
    pub fn as_expr(&self) -> Expr {
        match self {
            DeclTraitArg::Literal(value) => {
                crate::ast::Expr::Host(crate::ast::HostValue::new(value.clone()))
            }
            DeclTraitArg::Ast(expr) => (**expr).clone(),
            DeclTraitArg::Compiled(_) => {
                unreachable!("DeclTraitArg::as_expr called on a Compiled chunk")
            }
        }
    }
}

/// A declaration's custom traits as registration consumes them: the trait name
/// plus its optional argument.
pub type DeclTraits = [(String, Option<DeclTraitArg>)];

/// Pair a declaration's trait names with the arguments the compiler lowered for
/// them. `lowered` is index-aligned with `custom_traits`; a lowering site may
/// append an argument-less marker trait after building the list, so a shorter
/// list pads with `None` rather than misaligning.
fn zip_decl_trait_args(
    custom_traits: &[(String, Option<Expr>)],
    lowered: Vec<Option<DeclTraitArg>>,
) -> Vec<(String, Option<DeclTraitArg>)> {
    debug_assert!(lowered.len() <= custom_traits.len());
    custom_traits
        .iter()
        .map(|(name, _)| name.clone())
        .zip(lowered.into_iter().chain(std::iter::repeat_with(|| None)))
        .collect()
}

#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledSubDeclPlan {
    pub name: Symbol,
    /// The compiled chunk producing a runtime-resolved routine name, for
    /// `sub ::($name) {...}`. `None` for the ordinary literal-name declaration.
    pub name_chunk: Option<CompiledDeclExpr>,
    pub params: Arc<Vec<String>>,
    #[bincode(with_serde)]
    pub param_defs: Arc<Vec<ParamDef>>,
    pub return_type: Option<String>,
    pub associativity: Option<String>,
    #[bincode(with_serde)]
    pub signature_alternates: Vec<(Vec<String>, Vec<ParamDef>)>,
    /// Registration metadata for each `signature_alternates` slot (index-
    /// aligned), computed at plan lowering like `routine_metadata` is for the
    /// primary signature. Alternates used to register metadata-less, which
    /// left their fingerprint/facts caches to a lazy walk over `legacy_body`
    /// — a walk a body-less plan cannot serve (ADR-0019 C6e-3c).
    pub alternate_metadata: Vec<CompiledRoutineMetadata>,
    /// Stable keys of the bytecode routines compiled for the primary signature
    /// and its alternates. The compiler keeps this association explicit; the
    /// next adapter slice preserves it while importing modules and installs
    /// through these keys directly.
    pub compiled_routine_keys: Vec<Symbol>,
    /// The DECLARING frame's compile-time local slot for each free variable of
    /// the compiled bodies, resolved from `Compiler::local_map` at the sub's
    /// own textual emit point — the named-sub counterpart of
    /// `CompiledCode::free_var_parent_slots` (which `add_closure_code_baked`
    /// bakes for closures and which is never populated for a plan-derived
    /// named sub).
    ///
    /// ADR-0024's capture needs this. Under shadow slots a name occupies a
    /// distinct slot per declaring scope, all with the same string in
    /// `code.locals`, so a runtime name search cannot tell them apart; the
    /// original mainline-only implementation disambiguated by *liveness*
    /// ("only one slot named `a` is initialized right now"), which holds at
    /// mainline (no other block has run yet) but NOT inside a bare block,
    /// where earlier sibling blocks have already run and left their own
    /// same-named slots live. Empty when the plan compiled no bodies.
    pub free_var_decl_slots: Vec<(Symbol, u32)>,
    /// The subset of `free_var_decl_slots` whose `my` is declared in the
    /// sub's OWN scope — textually after the point its hoisted registration
    /// runs, so the hoisted pass finds the declaration not yet executed and
    /// seeds the cell the declaration later adopts (#9911; see
    /// `vm/vm_hoist_capture_cells.rs`). Set on the hoisted plan only.
    pub hoist_seed_slots: Vec<u32>,
    /// Under the static-outer latch (`crate::parser::static_outer_latch`), a sub
    /// declared below its unit's top level: every plain user lexical visible
    /// in the declaring scope -- later declarations of that scope included --
    /// with the DECLARING frame's slot that holds it there. The sub's code
    /// object then captures all of them, so its frame's lexical outer is its
    /// declaring block (`$CALLER::OUTER::x`, ADR-12529 amendment A1 (b),
    /// #18787). Baked when the declaring scope closes. Empty otherwise.
    pub static_view_slots: Vec<(Symbol, u32)>,
    /// The same set on the IN-SEQUENCE plan: the free variables whose `my`
    /// the sub's own scope declares before it, so the in-sequence
    /// registration finds that scope's own binding in the slot. A slot
    /// sibling scopes share (`CompiledCode::multi_scope_slots`) may be boxed
    /// from what it holds only then (ADR-12529 §3, slice 23).
    pub own_scope_decl_slots: Vec<u32>,
    /// A sub declared inside a routine body: one entry per free variable,
    /// naming the hidden local of the DECLARING frame that each activation
    /// binds to that variable's cell (mutsu#9111; see
    /// `vm/vm_lexsub_aliases.rs`). Empty for a mainline or bare-block sub,
    /// which ADR-0024's `unit_lexicals` buckets serve instead.
    pub lexsub_free_aliases: Vec<LexSubFreeAlias>,
    pub multi: bool,
    pub is_rw: bool,
    pub is_raw: bool,
    pub is_export: bool,
    pub export_tags: Vec<String>,
    pub is_test_assertion: bool,
    pub is_hidden_from_backtrace: bool,
    pub supersede: bool,
    pub scope: crate::ast::SubScope,
    pub custom_traits: Vec<(String, Option<DeclTraitArg>)>,
    /// Which registration this plan is for (see [`crate::ast::DeclPass`]).
    pub pass: crate::ast::DeclPass,
    pub fingerprint: Option<u64>,
    /// Registration metadata derived once while lowering the declaration.
    /// Keeping it beside the plan prevents the registry adapter from walking
    /// `legacy_body` merely to reconstruct signature and identity facts.
    pub routine_metadata: CompiledRoutineMetadata,
    /// Set by the compiler's frame-lexical routine pass
    /// (`compiler/frame_lexical_routines.rs`, ADR-0113) when this declaration
    /// is a `my sub` the enclosing routine body only ever *calls* by name.
    /// Executing the plan then derives the routine's definition once per
    /// interpreter and binds nothing in the program-global registry; every
    /// call site resolves it through [`CompiledCode::lexical_routines`].
    pub frame_lexical: Option<FrameLexicalRef>,
    /// The synthetic lexical import set of the block that declares this
    /// plain built-in operator routine (`sub infix:<**>` below the unit's
    /// top level, #17771): the registration binds it there and leaves the
    /// unit's operator gate alone (`runtime::block_operator_sets`).
    pub block_operator_set: Option<Symbol>,
    /// Declared in a block of its unit's mainline (not at the unit's top
    /// level, not in a routine or closure): a registration over a unit-level
    /// routine of the same key is one a unit-level routine does not see
    /// (ADR-20766, `runtime/block_routine_shadow.rs`).
    pub mainline_block: bool,
    /// A frame-lexical routine the body also reads as a code object
    /// (`&name`). Each execution of the declaration then mints the callable
    /// identity a registration would have, so every `&name` read in one
    /// activation of the enclosing routine denotes the same routine object.
    pub frame_lexical_value: bool,
    /// The declaration's site (ADR-20879 R1): the run's registration starts
    /// from the static prototype a parse-time `BEGIN` left for it, if any.
    #[bincode(with_serde)]
    pub site: crate::ast::parsed::RoutineSite,
}

/// One free variable of a routine-nested sub and the hidden local its
/// declaring frame binds to it (mutsu#9111). `var` is the env key (`p` for
/// `$p`, `@a` for `@a`); `var_slot` is the declaring frame's own slot for it,
/// or `None` when it belongs to an enclosing frame and reaches this one as a
/// captured binding; `alias` / `alias_slot` name the hidden local.
/// `env_param` marks a slotless variable the declaring frame itself binds by
/// name in its env: a single `for ... -> $i` loop parameter (mutsu#10512).
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct LexSubFreeAlias {
    pub var: Symbol,
    pub var_slot: Option<u32>,
    pub env_param: bool,
    pub alias: Symbol,
    pub alias_slot: u32,
}

/// Identity of a frame-lexical routine (ADR-0113): the routine's bare name,
/// the package its compiled body was keyed under, and that body's
/// fingerprint. All three are compile-time facts, so a call site and the
/// declaration agree on the key without consulting the registry.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct FrameLexicalRef {
    pub name: Symbol,
    pub package: Symbol,
    pub fingerprint: u64,
}

/// When a call keeps the registry entries of the routines its body declares
/// ([`CompiledCode::inner_routine_escape`]).
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum InnerRoutineEscape {
    /// Never: the code that can outlive the call holds their bindings.
    Bound,
    /// When the call returns a code object or a lazy list.
    Returned,
    /// Then, and when the call made a closure: one of them names a routine.
    Captured,
}

/// What an `EVAL` call sees of the scopes it is written in
/// ([`CompiledCode::eval_scopes`]).
#[derive(Debug, Clone, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct EvalScope {
    /// The variables those scopes declare, sorted.
    pub names: Vec<String>,
    /// The routines the blocks and routine bodies among them declare, which
    /// the code of the unit reaches through their `&name` bindings.
    pub routines: Vec<Symbol>,
}

#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledRoutineMetadata {
    #[bincode(with_serde)]
    pub effective_param_defs: Vec<ParamDef>,
    pub empty_sig: bool,
    pub has_non_nil_return: bool,
    pub is_stub: bool,
    pub has_param_return_redeclaration: bool,
    /// Whether the declared `--> spec` names a definite return *value*
    /// (`--> Nil`, `--> 42`, `--> some-lowercase-term`) rather than a return
    /// *type* constraint, decided once here at plan lowering from
    /// `Compiler::definite_return_value` (parser-registry
    /// based, so it already sees every `subset`/`class`/`role`/`grammar`/
    /// `enum` declared anywhere in the file). Registration must consult this
    /// instead of re-deriving the same classification against the
    /// interpreter's own runtime type registry, which reflects execution
    /// order rather than declaration order — a hoisted sub's signature is
    /// validated before an earlier-or-later `subset` statement has actually
    /// run (#8657).
    ///
    /// `None` when the parser cannot classify the spec (a lowercase name that
    /// may be an imported type alias, #11706): registration then asks the
    /// runtime twin, which can see `is_type_alias_constant`.
    pub is_definite_return_value: Option<bool>,
    /// The OTF-gate body predicates, computed once at plan lowering (ADR-0019
    /// C6e): registration seeds `FunctionDef::body_facts_cache` from this, so
    /// a plan-derived def never has to re-walk its body on a lazy cache miss —
    /// which a body-less def will not be able to serve once `legacy_body` is
    /// dropped.
    pub body_facts: crate::ast::RoutineBodyFacts,
    /// [`crate::ast::function_body_fingerprint`] over the declaration exactly
    /// as the installed def will carry it (plan params, *effective* param
    /// defs, body). Registration seeds `FunctionDef::body_fp_cache` from it,
    /// so multi-candidate identity, `state` scoping and wrap chains keep the
    /// original body's fingerprint once `legacy_body` is dropped (C6e-3).
    pub body_fingerprint: u64,
    /// Whether the *declared* body is empty. Registration treats an empty-body
    /// same-signature re-registration as a forward-declaration no-op; that
    /// judgment must come from the declaration, not from the (possibly
    /// dropped) `legacy_body` payload (C6e-3).
    pub body_is_empty: bool,
}

/// Registration metadata for one declared signature of a sub declaration,
/// computed at plan lowering (ADR-0019 C6e). Called once for the primary
/// signature and once per `signature_alternates` slot — the body is shared,
/// but the signature-derived fields (effective param defs, fingerprints,
/// identity) differ per slot.
pub fn compiled_routine_metadata(
    params: &[String],
    param_defs: &[ParamDef],
    body: &[Stmt],
    is_definite_return_value: Option<bool>,
    is_rw: bool,
    is_raw: bool,
    outer_args: crate::ast::parsed::OuterArgs,
) -> CompiledRoutineMetadata {
    // `is_rw` / `is_raw` are carried on the plan itself; the only lvalue fact
    // the body contributes is whether it spells `return-rw` (see
    // `RoutineBodyFacts::uses_return_rw`).
    let _ = (is_rw, is_raw);
    let (uses_positional, uses_named) = if params.is_empty() && param_defs.is_empty() {
        let (positional, named) = crate::ast::implicit_args::auto_signature_uses(body);
        (positional && !outer_args.array, named && !outer_args.hash)
    } else {
        (false, false)
    };
    let mut effective_param_defs = param_defs.to_vec();
    if effective_param_defs.is_empty() && params.is_empty() {
        if uses_positional {
            effective_param_defs.push(implicit_legacy_param("@_"));
        }
        if uses_named {
            effective_param_defs.push(implicit_legacy_param("%_"));
        }
        crate::ast::slurpy_elems::mark_exposed_slurpies(&mut effective_param_defs, body);
    }
    CompiledRoutineMetadata {
        empty_sig: params.is_empty() && effective_param_defs.is_empty(),
        has_non_nil_return: body_contains_non_nil_return(body),
        is_stub: is_stub_routine_body(body),
        // Only the Signature-literal spelling `&b:(--> Bool)` counts — see
        // `validate_callable_param_return_redeclaration`.
        has_param_return_redeclaration: param_defs.iter().any(|pd| {
            pd.type_constraint.is_some()
                && pd.sub_signature.is_none()
                && pd
                    .code_signature
                    .as_ref()
                    .is_some_and(|(_, ret)| ret.is_some())
        }),
        is_definite_return_value,
        body_facts: crate::ast::RoutineBodyFacts {
            needs_interpreter: crate::routine_scans::declares_type_at_top(body),
            declares_state: crate::routine_scans::declares_state(body),
            uses_return_rw: body_uses_return_rw(body),
            result_is_decontainerized: crate::ast::result_decont::result_is_decontainerized(
                &effective_param_defs,
                body,
            ),
            result_is_fresh_call: crate::ast::result_decont::raw_result_is_fresh_call(body),
            registration_identity: crate::ast::registration_identity_fingerprint(
                params,
                &effective_param_defs,
                body,
            ),
        },
        // Hash the declaration exactly as the installed def will carry it:
        // plan params + *effective* param defs + body (see the field doc).
        body_fingerprint: crate::ast::function_body_fingerprint(
            params,
            &effective_param_defs,
            body,
        ),
        body_is_empty: body.is_empty(),
        effective_param_defs,
    }
}

/// Whether a routine body contains an explicit `return-rw` call anywhere a
/// routine's return value can come from: a statement, a `return`, a branch of
/// an `if`/`given`/`when`/loop body, an operand, or a ternary arm
/// (`$flag ?? return-rw c<x> !! return-rw c<y>`). Such a routine hands its
/// caller a container without the `is rw` trait (ADR-0059).
// Cost: O(n), n = size of `stmts` outside nested code objects.
pub fn body_uses_return_rw(stmts: &[Stmt]) -> bool {
    crate::routine_scans::uses_return_rw(stmts)
}

fn implicit_legacy_param(name: &str) -> ParamDef {
    ParamDef {
        implicit_invocant: Default::default(),
        does_target: Default::default(),
        elems_exposed: Default::default(),
        elems_slipped: Default::default(),
        target: Default::default(),
        spans: Default::default(),
        trait_host: Default::default(),
        type_capture: None,
        type_capture_smiley: None,
        name: name.to_string(),
        default: None,
        multi_invocant: true,
        required: false,
        named: false,
        named_alias: false,
        slurpy: true,
        double_slurpy: false,
        onearg: false,
        sigilless: false,
        type_constraint: None,
        literal_value: None,
        sub_signature: None,
        where_constraint: None,
        traits: Vec::new(),
        optional_marker: false,
        outer_sub_signature: None,
        code_signature: None,
        is_invocant: false,
        shape_constraints: None,
        block_param: false,
        code: Default::default(),
        trait_args: Vec::new(),
    }
}

fn is_stub_routine_body(body: &[Stmt]) -> bool {
    crate::ast::stub::is_stub_body(body)
}

/// Recursively surface `has`-attribute names nested inside a `sub`/`method`
/// within a class body (`class C { sub f { has $.x } }`,
/// `class C { method m { has $.x } }`), or inside any control-flow block
/// nested within either (`class C { method m { if $c { has $.y } } } }`,
/// #8441) — a thin projection over [`collect_nested_has_decl_stmts`] below,
/// which `class_body_plan` uses to give each such nested declaration its own
/// trailing `Attr` op (ADR-0019 D6-4). `our`/`my` (class-level) attributes
/// are excluded here, as they are not part of per-instance `$!attr`
/// validation.
fn collect_nested_has_decl_names(stmts: &[Stmt], out: &mut Vec<Symbol>) {
    let mut found = Vec::new();
    collect_nested_has_decl_stmts(stmts, &mut found);
    for stmt in found {
        if let Stmt::HasDecl {
            name,
            is_our,
            is_my,
            ..
        } = stmt
            && !*is_our
            && !*is_my
        {
            out.push(*name);
        }
    }
}

/// The set of attribute names a class declares directly in its own body
/// (ADR-0019 D2a), matching `run_class_body`'s pre-scan: top-level `has`
/// declarations (after flattening `has ($a, $b)` list-form
/// `SyntheticBlock`s) plus any `has` nested inside a `sub` in the body.
/// Precomputed once at plan lowering instead of re-walked on every
/// registration.
fn class_own_attribute_names(body: &[Stmt]) -> Vec<Symbol> {
    let mut names: Vec<Symbol> = crate::ast::scope_members(body)
        .filter_map(|stmt| match stmt {
            Stmt::HasDecl {
                name,
                is_our,
                is_my,
                ..
            } if !*is_our && !*is_my => Some(*name),
            _ => None,
        })
        .collect();
    collect_nested_has_decl_names(body, &mut names);
    names
}

/// Names a class (or role) body `my`/`state`-declares at its own top level (ADR-0019
/// D6-1), mirroring `persist_class_body_statics`'s `declared_statics` scan:
/// a top-level `Stmt::VarDecl` that is neither `our` nor `dynamic`, plus every
/// sigil-less `constant` under its term key (`\kk`), `our` or not. A bound
/// `@`/`%` declaration (`my %h := ...`) is wrapped in a parser
/// `SyntheticBlock`, which is not a scope: its declaration is the body's own,
/// so the synthetic blocks are opened (a missed one left the name out of the
/// class's statics and its methods read a same-named lexical of whichever
/// module was loaded first). Precomputed once at plan lowering instead of
/// re-walked on every registration.
// Cost: O(n), n = statements of the body plus those in its synthetic blocks.
fn class_declared_static_names(body: &[Stmt]) -> Vec<Symbol> {
    // A sigilless `my \x` and a `constant x` live under their term key
    // (`\x`): two classes of one package that each declare `constant type`
    // must each keep their own, or the later class's methods read whichever
    // body ran last through the package's lexicals (Avro's `Map`/`Fixed`).
    let term_names: Vec<&str> = body_term_decl_names(body);
    crate::ast::scope_statements(body)
        .into_iter()
        .filter_map(|stmt| match stmt {
            // A sigil-less `constant` (`our`-scoped by default) is a lexical
            // term of the body too, stored under its term key. Without it, a
            // second class body's `constant kk` found the first one's leaked
            // `\kk` in the enclosing package block's env, wrote through it,
            // and was never persisted as its own static: every class's
            // methods then read the last body's value (#21956).
            Stmt::VarDecl {
                name,
                is_dynamic: false,
                constant: Some(crate::ast::ConstantSigil::Term),
                ..
            } => Some(crate::term_names::term_key_sym(Symbol::intern(name))),
            Stmt::VarDecl {
                name,
                is_dynamic: false,
                constant: Some(_),
                ..
            } if !name.starts_with(['$', '@', '%', '&']) => {
                Some(Symbol::intern(&crate::term_names::term_key(name)))
            }
            // A sigilless `my \x` also by its mark: a class body's
            // declaration need not sit in a `TermDeclGroup` (#22295).
            Stmt::VarDecl {
                name,
                is_our: false,
                is_dynamic: false,
                marks,
                ..
            } if term_names.contains(&name.as_str()) || marks.sigilless_decl => {
                Some(Symbol::intern(&crate::term_names::term_key(name)))
            }
            Stmt::VarDecl {
                name,
                is_our: false,
                is_dynamic: false,
                ..
            } => Some(Symbol::intern(name)),
            _ => None,
        })
        .collect()
}

/// The names of the sigilless `my \x` declarations at a body's top level
/// (their `VarDecl`s sit in a `TermDeclGroup`).
// Cost: O(n), n = statements of the body plus those in its synthetic blocks.
fn body_term_decl_names(body: &[Stmt]) -> Vec<&str> {
    use crate::ast_visit::{Visit, walk_stmt};
    struct TermDecls<'ast>(Vec<&'ast str>, bool);
    impl<'ast> Visit<'ast> for TermDecls<'ast> {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            match stmt {
                Stmt::TermDeclGroup(_) => {
                    let outer = std::mem::replace(&mut self.1, true);
                    walk_stmt(self, stmt);
                    self.1 = outer;
                }
                Stmt::VarDecl { name, .. } if self.1 => self.0.push(name.as_str()),
                _ if matches!(stmt, crate::ast::sequence!(_)) => walk_stmt(self, stmt),
                _ => {}
            }
        }
    }
    let mut v = TermDecls(Vec::new(), false);
    crate::ast_visit::walk_stmts(&mut v, body);
    v.0
}

/// Names declared inside the loops (`for`/`while`/`loop`) at a class body's
/// top level, except those the body also declares itself. A loop body is the
/// whole scope of its `my`s: nothing outside it (no method) can read them, so
/// their last-iteration copy in the env is stale, not a static. A bare block
/// is left alone: its methods close over its lexicals.
///
/// A static the body declares with `my` is listed too when a nested scope
/// declares the package's variable of the name (`my $q; { our $q = 5 }`): the
/// value under the qualified name is then not the static's (#23622).
// Cost: O(n), n = size of the body's subtree.
fn class_nested_decl_names(body: &[Stmt]) -> Vec<Symbol> {
    use crate::ast_visit::{Visit, walk_stmt};
    struct LoopDecls(std::collections::HashSet<String>);
    impl<'ast> Visit<'ast> for LoopDecls {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            match stmt {
                Stmt::For { body, .. } | Stmt::While { body, .. } | Stmt::Loop { body, .. } => {
                    crate::ast::collect_all_my_decl_names(body, &mut self.0);
                }
                _ => walk_stmt(self, stmt),
            }
        }
    }
    let mut v = LoopDecls(std::collections::HashSet::new());
    for stmt in body {
        v.visit_stmt(stmt);
    }
    // A name the body also declares at its own top level (any kind: `my`,
    // `our`, `constant`) is that declaration's, not the loop's.
    for stmt in crate::ast::scope_statements(body) {
        if let Stmt::VarDecl { name, .. } = stmt {
            v.0.remove(name.as_str());
        }
    }
    struct OurDecls(std::collections::HashSet<String>);
    impl<'ast> Visit<'ast> for OurDecls {
        fn visit_stmt(&mut self, stmt: &'ast Stmt) {
            if let Stmt::VarDecl {
                name, is_our: true, ..
            } = stmt
            {
                self.0.insert(name.clone());
            }
            walk_stmt(self, stmt);
        }
    }
    let mut ours = OurDecls(std::collections::HashSet::new());
    crate::ast_visit::walk_stmts(&mut ours, body);
    if !ours.0.is_empty() {
        v.0.extend(
            class_declared_static_names(body)
                .into_iter()
                .map(|sym| sym.resolve())
                .filter(|name| ours.0.contains(name)),
        );
    }
    // Sorted: `HashSet` iteration order differs per process, and this plan is
    // compared byte-for-byte between a cached and a fresh compile
    // (`MUTSU_PRECOMP_VERIFY`).
    let mut names: Vec<&String> = v.0.iter().collect();
    names.sort_unstable();
    names.into_iter().map(|n| Symbol::intern(n)).collect()
}

/// The declaring frame's lexicals a type's methods may capture, once the names
/// the type body itself `my`/`state`-declares are taken out.
///
/// Such a declaration shadows a same-named lexical of the declaring frame for
/// every method of the type: the method reads the body's static, which the
/// class/role registration supplies on method entry. Capturing the frame's slot
/// of that name would install the OUTER value over the static (the captured
/// environment is applied after the statics), so the name is not an outer
/// lexical of this type. `my $x = 1; class A { my $x = 7; method m { $x } }`
/// answers 7, as in Raku.
// Cost: O(s * d), s = the frame's lexical slots, d = the body's declared statics.
fn outer_lexical_slots_unshadowed(
    slots: Vec<(Symbol, u32)>,
    declared_static_names: &[Symbol],
) -> Vec<(Symbol, u32)> {
    if declared_static_names.is_empty() {
        return slots;
    }
    slots
        .into_iter()
        .filter(|(outer, _)| !declared_static_names.contains(outer))
        .collect()
}

/// Pre-scan facts for a role body (ADR-0019 D2a), mirroring the combined
/// loop in `Interpreter::walk_role_body`: attribute names the role declares,
/// module names it `use`s/`need`s/`import`s, and types it declares in its
/// own body. All three are pure syntactic facts, precomputed once at plan
/// lowering instead of re-walked on every registration.
fn role_body_prescan(body: &[Stmt]) -> (Vec<Symbol>, Vec<String>, Vec<String>) {
    let mut own_attribute_names = Vec::new();
    let mut used_modules = Vec::new();
    let mut declared_types = Vec::new();
    for stmt in crate::ast::scope_members(body) {
        match stmt {
            Stmt::HasDecl { name, .. } => own_attribute_names.push(*name),
            Stmt::Use { module, .. } | Stmt::Need { module } | Stmt::Import { module, .. } => {
                used_modules.push(module.clone());
            }
            // An enum's members are value constraints a method signature in
            // the same body may name (`multi method construct(FitWindow, ...)`
            // in PDF::Destination), declared along with the enum.
            Stmt::EnumDecl { name, variants, .. } => {
                declared_types.push(name.resolve());
                declared_types.extend(variants.iter().map(|(member, _)| member.clone()));
            }
            Stmt::SubsetDecl { name, .. }
            | Stmt::ClassDecl { name, .. }
            | Stmt::RoleDecl { name, .. } => declared_types.push(name.resolve()),
            _ => {}
        }
    }
    (own_attribute_names, used_modules, declared_types)
}

/// Whether the role body is a stub declaration (ADR-0019 D7-1/D9-1),
/// mirroring `Interpreter::role_body_is_stub`: any top-level statement is a
/// yada-stub call (`...`/`!!!`/`???`). Unlike the class side's
/// `is_stub_routine_body`, this does not require the stub to be the body's
/// only statement — precomputed at plan lowering instead of re-walked on
/// every registration.
fn role_body_is_stub(body: &[Stmt]) -> bool {
    body.iter().any(|s| {
        matches!(s, Stmt::Expr(Expr::Call { name, .. })
            if crate::ast::stub::is_marker(name.as_str()))
    })
}

/// Precompute a typed `CompiledMethodDecl` for each top-level `method`/
/// `submethod` declaration in a class/role body (ADR-0019 D3-7), in the same
/// `SyntheticBlock`-flattened order `compile_method_name_chunks` already
/// walks — so the two vecs share one position cursor at registration time.
/// This moves `CompiledMethodDecl::from_stmt`'s destructure from "once per
/// registration" (`class_body_method_decl`/`role_body_method_decl`, which can
/// re-run for a class declared inside a loop or a repeatedly-called sub) to
/// "once, at compile time".
fn compile_method_decls(body: &[Stmt]) -> Vec<CompiledMethodDecl> {
    crate::ast::scope_members(body)
        .filter_map(|stmt| match stmt {
            Stmt::MethodDecl { .. } => Some(CompiledMethodDecl::from_stmt(stmt)),
            _ => None,
        })
        .collect()
}

/// Whether a routine body `return`s a non-Nil argument *in the routine's own
/// scope* — the statements rakudo checks against a definite return value
/// (`--> True`, `--> Nil`, `--> 42`). Rakudo resets `%*SIG_INFO` in every
/// `block`/`pblock` (Grammar.nqp), so a `return` inside `if $x { ... }`,
/// `for ... { ... }` or a bare `{ ... }` is never checked: it just returns its
/// argument. Statement-modifier forms (`return 1 if $x`, `return 1 for @a`)
/// open no block and are rejected like a direct `return`, and so is an
/// expression-position `return` (`1 and return 5`) (Usage::Utils'
/// `sub say-coloured(... --> True)` returns `True` from inside an `if`).
// Cost: O(n), n = size of the routine's own scope (blocks are not entered).
pub fn body_contains_non_nil_return(stmts: &[Stmt]) -> bool {
    crate::routine_scans::has_non_nil_return(stmts)
}

#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledClassDeclPlan {
    pub name: Symbol,
    /// The compiler has already made this literal declaration name absolute.
    pub name_is_prequalified: bool,
    /// The compiled chunk producing a runtime-resolved type name
    /// (`class ::($name) {...}`). `None` for the ordinary literal-name form.
    pub name_chunk: Option<CompiledDeclExpr>,
    pub parents: Vec<String>,
    pub class_is_rw: bool,
    pub is_hidden: bool,
    pub is_lexical: bool,
    pub hidden_parents: Vec<String>,
    pub does_parents: Vec<String>,
    /// The subset of `parents` contributed by an `also is Parent` statement in
    /// the class body rather than by the declaration header (see
    /// `ast::Stmt::ClassDecl::body_parents`). Registration may defer resolving
    /// such a parent until after the body has run, since the body itself can be
    /// what brings it into scope.
    pub body_parents: Vec<String>,
    pub repr: Option<String>,
    /// Declared with the `native` declarator (`ast::Stmt::ClassDecl::is_native`).
    pub is_native: bool,
    /// A `grammar` declaration: when its `is` names all turn out to be traits
    /// (`grammar G is marked`, a user `trait_mod:<is>`), registration falls
    /// back to the default `Grammar` parent, which the parser adds only when
    /// no `is` clause is written (#21410).
    pub is_grammar: bool,
    /// Its `Grammar` parent is the default one, so it is the core class even
    /// where a type of the program has that name.
    pub implicit_grammar_parent: bool,
    /// Declared in a block nested inside its code (`{ my class C { } }`),
    /// not in the code's own top scope: a by-name lookup of a lexical type
    /// before its declaration is reached considers only top-scope ones
    /// (`Interpreter::running_code_lexical_type`, #22010).
    pub in_nested_scope: bool,
    /// The export tags of an `is export` class published without an export statement
    /// (`ast::Stmt::ClassDecl::export_tags`).
    pub export_tags: Option<Vec<String>>,
    /// The `EXPORTHOW` declarator keyword (`ast::PackageMarks::declarator`).
    pub declarator: Option<String>,
    /// `ast::PackageMarks::source_compound_name`.
    /// `ast::PackageMarks::parent_spellings`.
    pub parent_spellings: Vec<(String, String)>,
    pub source_compound_name: Option<String>,
    pub language_version: String,
    pub custom_traits: Vec<(String, Option<DeclTraitArg>)>,
    /// Which registration this plan is for (see [`crate::ast::DeclPass`]).
    pub pass: crate::ast::DeclPass,
    pub decl_id: u64,
    /// Whether the declared body is a yada stub (ADR-0019 D1). Precomputed at
    /// plan lowering so registration never re-walks the raw body to judge
    /// this — mirrors `CompiledRoutineMetadata::is_stub` for subs.
    pub is_stub: bool,
    /// `trusts SomeClass` declarations at the top level of the body,
    /// precomputed at plan lowering (ADR-0019 D1) instead of scanning the
    /// raw body for `Stmt::TrustsDecl` at registration time.
    pub trusts: Vec<Symbol>,
    /// Attribute names this class declares directly in its own body
    /// (ADR-0019 D2a), precomputed at plan lowering instead of
    /// `run_class_body` re-scanning the (flattened, nested-sub-surfaced)
    /// body on every registration.
    pub own_attribute_names: Vec<Symbol>,
    /// Precompiled typed descriptor for each of the class's own attributes
    /// (ADR-0019 D2b remainder), keyed by attribute name — `class_body_has_decl`
    /// looks a descriptor up by the `Stmt::HasDecl` it is currently visiting
    /// instead of calling `CompiledAttrDecl::from_stmt` on the raw statement
    /// at registration time (falling back to `from_stmt` only on a lookup
    /// miss, e.g. a class-level `our`/`my` attribute, which this vec excludes
    /// the same way `own_attribute_names` does). Every declaration-time
    /// expression each descriptor carries (`is default(...)`, `default`,
    /// `where_constraint`) is precompiled to a `Literal`/`Compiled` chunk
    /// (ADR-0019 D2c-1/D2c-4).
    pub attr_decls: Vec<(Symbol, CompiledAttrDecl)>,
    /// Precompiled runtime-resolved-name chunk for each top-level `method`/
    /// `submethod` declaration in the body (ADR-0019 D3-1), one entry per
    /// method in the order `run_class_body`'s `SyntheticBlock`-flattened walk
    /// encounters them (`None` for a method with no computed name). Read by
    /// position, not by name: an indirect `method ::($name) {...}` name has
    /// no guaranteed-unique fallback name to key on the way attributes do.
    pub method_name_chunks: Vec<Option<CompiledDeclExpr>>,
    /// Precompiled typed mirror of each top-level `method`/`submethod`
    /// declaration in the body (ADR-0019 D3-7), position-aligned with
    /// `method_name_chunks` (built by the same flattened walk). Registration
    /// reads a clone by position instead of calling `CompiledMethodDecl::from_stmt`
    /// on the raw statement every time the class declaration executes.
    pub method_decls: Vec<CompiledMethodDecl>,
    /// Lexicals visible in the enclosing frame at this declaration site.
    /// Method compilation uses a fresh scope, so this distinguishes genuine
    /// outer lexicals from class-body statics and lexicals declared later.
    pub method_outer_lexical_slots: Vec<(Symbol, u32)>,
    /// The declaring frame's local slots a class-body `:=` declaration binds
    /// (`class C { my $w := $z }`, `my \x := $z`) or an attribute's
    /// declaration expressions read (`has $.n = $z`), a subset of
    /// `method_outer_lexical_slots`. Registration boxes each into a shared
    /// cell before the body runs, so the body-scoped name aliases the outer
    /// variable's container instead of a snapshot of its value (#10682).
    pub body_bind_source_slots: Vec<u32>,
    /// Names the class body `my`/`state`-declares at its own top level
    /// (ADR-0019 D6-1), precomputed at plan lowering instead of
    /// `persist_class_body_statics` re-walking the raw body on every
    /// registration to decide which lexicals are body statics.
    pub declared_static_names: Vec<Symbol>,
    /// Names declared by a `my`/`state` or a block parameter in a block NESTED
    /// in the class body (a file-scope `for` of a `unit class`), precomputed at
    /// plan lowering. They are the body's stale per-iteration copies, not
    /// statics: `persist_class_body_statics` must not publish them (#17022).
    pub nested_decl_names: Vec<Symbol>,
    /// Precompiled argument chunks for each bracketed `is Parent[Args]`/
    /// `does Role[Args]`/`hides Parent[Args]` parent (ADR-0019 D4-2), keyed
    /// by the same concatenated parent string that `parents`/`does_parents`/
    /// `hidden_parents` use as a registry lookup key. Only entries whose
    /// bracket content parsed as a clean expression list (D4-1) appear here;
    /// Evaluated at composition time (ADR-0019 D4-3) instead of
    /// `resolve_role_candidate` re-parsing the concatenated parent string.
    pub parent_arg_chunks: Vec<(String, Vec<DeclTraitArg>)>,
    /// Ordered, typed mirror of the flattened class body (ADR-0019 D6-3a),
    /// one op per statement — the sole driver of `run_class_body`'s dispatch
    /// loop since D6-4 (the same `SyntheticBlock`-flattened top level, with
    /// nested-sub `has` declarations appended at the end — see
    /// [`class_body_plan`]). The already-typed arms (`Attr`/`Method`/
    /// `Does`/`ClassSub`) carry only a name/marker, since their real
    /// payload already lives in `attr_decls`/`method_decls`/
    /// `parent_arg_chunks`; the remaining arms carry their raw statement
    /// alongside their precompiled `chunk`.
    pub body_plan: Vec<ClassBodyOp>,
}

/// One class-body statement, typed (ADR-0019 D6-3a). See
/// [`CompiledClassDeclPlan::body_plan`].
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum ClassBodyOp {
    /// A top-level (or nested-sub) `has` declaration. Its typed descriptor
    /// lives in `attr_decls`, keyed by this same name (ADR-0019 D10:
    /// `attr_decls` covers a class-level `our`/`my` attribute too, so no
    /// raw-statement fallback is needed here — see `class_body_has_decl`).
    Attr { name: Symbol, sigil: char },
    /// A `method`/`submethod` declaration. Advances the existing
    /// `method_name_chunks`/`method_decls` position cursor.
    Method,
    /// A body-level `also does Role` clause.
    Does {
        name: Symbol,
        args: Option<Vec<DeclTraitArg>>,
    },
    /// A `sub` declaration. Runs like `Other` (via `chunk`), plus carries
    /// the fact that a successful registration also needs the
    /// `class_subs` tail-probe `run_class_body` performs after executing it.
    ClassSub {
        name: Symbol,
        chunk: Option<CompiledDeclExpr>,
        /// A hoisted copy of `chunk` (mirrors
        /// `Compiler::hoist_sub_decls` at the compilation-unit level, ADR-0041
        /// §9), registered by `run_class_body` before any class-body statement
        /// runs. Raku hoists a `sub`'s name to the top of its enclosing scope
        /// at compile time regardless of what kind of scope that is, so a
        /// class-body statement above the `sub`'s textual position must be
        /// able to call it — e.g. `Date::Calendar::Hijri`'s
        /// `my ($f0, $g0) = make-fct(...)` above `sub make-fct(...) {...}`.
        /// `chunk` itself still runs at its normal position, unchanged, and
        /// performs the real (non-hoisted) registration that later BEGIN-time
        /// code sees as "reached" (`Interpreter::mark_hoisted_decl_reached`).
        hoist_chunk: Option<CompiledDeclExpr>,
        #[bincode(with_serde)]
        raw: Stmt,
        /// See [`ClassBodyOp::Other::is_compile_time_phaser`]. Always
        /// `false` for a `sub` declaration (a `Stmt::SubDecl` never matches
        /// the phaser shapes), carried so `class_body_other_stmt` (which
        /// handles both `ClassSub` and `Other`) reads one flag.
        is_compile_time_phaser: bool,
    },
    /// `our &baz ::= &bar` — alias a method under a new name.
    CodeAlias {
        chunk: Option<CompiledDeclExpr>,
        #[bincode(with_serde)]
        raw: Stmt,
    },
    /// A `proto method`/`proto submethod` declaration.
    ProtoMethod {
        chunk: Option<CompiledDeclExpr>,
        #[bincode(with_serde)]
        raw: Stmt,
    },
    /// A `will leave { ... }`-style class-body-scoped LEAVE phaser.
    LeavePhaser {
        chunk: Option<CompiledDeclExpr>,
        #[bincode(with_serde)]
        raw: Stmt,
    },
    /// A `token`/`rule` declaration inside a class body (ADR-0019 F7 slice
    /// 2), precomputed as a typed [`CompiledTokenDeclPlan`] instead of
    /// falling into `Other`'s raw-`Stmt` fallback. A class body's own
    /// package is fixed and known at class-declaration compile time
    /// (unlike a role body's, whose composing package is only known at
    /// composition — see [`RoleBodyOp::Deferred`]/`DeferredBodyOpKind::TokenRule`,
    /// which keeps the raw-`Stmt` fallback for exactly that reason), so
    /// `run_class_body` calls `register_token_decl` straight from this
    /// plan's fields instead of OTF-recompiling the statement through
    /// `run_block_raw` on every registration. The regex body itself
    /// (`raw_body`) stays interpreter-executed, unchanged — ADR-0009's own
    /// execution model, not something this migration touches.
    TokenRule { plan: CompiledTokenDeclPlan },
    /// Everything else (`use`/`need`, nested `class`/`role`, BEGIN/CHECK,
    /// EVAL, `my`/`our` lexicals, ...).
    Other {
        chunk: Option<CompiledDeclExpr>,
        #[bincode(with_serde)]
        raw: Stmt,
        /// Whether `raw` is a `BEGIN` phaser or an `EVAL` call (ADR-0019
        /// D10 follow-up): it can change the class itself (`EVAL q[has
        /// $.x]`), so a re-entered declaration takes the full path.
        may_change_class: bool,
        /// Whether `raw` is a `BEGIN`/`CHECK` phaser (ADR-0019 D10
        /// follow-up), precomputed here so `class_body_other_stmt` reads a
        /// flag instead of re-matching `raw`'s shape to decide whether a
        /// `has`-attribute declaration it executes should attach to the
        /// class being defined.
        is_compile_time_phaser: bool,
    },
}

/// Lower a class body into its ordered, typed op mirror (ADR-0019 D6-3a):
/// take the body's scope members ([`crate::ast::scope_members`], keeping a
/// bind group whole), classify each statement, then
/// append nested-sub `has` declarations as more `Attr` ops. Since D6-4,
/// this is the sole source `run_class_body` walks — there is no separate
/// runtime-side flatten/append pass to mirror any more.
///
/// Also tracks the running `Stmt::SetLine` value while walking the flattened
/// list, exactly like `Compiler::compile_method_body_keys` does for a method
/// declaration's own line: a class body's `token`/`rule` statement carries no
/// line of its own (see [`CompiledTokenDeclPlan::source_line`]), only the
/// `SetLine` marker immediately preceding it in the body does.
pub fn class_body_plan(body: &[Stmt]) -> Vec<ClassBodyOp> {
    let mut flattened: Vec<&Stmt> = crate::ast::scope_members(body).keep_bind_groups().collect();
    collect_nested_has_decl_stmts(body, &mut flattened);
    let mut decl_line: Option<i64> = None;
    flattened
        .iter()
        .map(|stmt| {
            if let Stmt::SetLine(line, _) = stmt {
                decl_line = Some(*line);
            }
            classify_class_body_stmt(stmt, decl_line)
        })
        .collect()
}

impl CompiledClassDeclPlan {
    /// Have registration box the declaring frame's slots named in `names`
    /// too. A `my` of the frame is boxed where it is declared, a parameter
    /// only here: `sub f($a) { class { has $.n = $a } }` constructs the class
    /// after `f` has returned.
    // Cost: O(n * s), n = `names`, s = the frame's lexical slots.
    pub fn box_outer_slots(&mut self, names: &[Symbol]) {
        for (name, slot) in &self.method_outer_lexical_slots {
            if names.contains(name) && !self.body_bind_source_slots.contains(slot) {
                self.body_bind_source_slots.push(*slot);
            }
        }
    }
}

/// The outer-lexical slots a type body's `:=` declarations bind: for each
/// [`Stmt::BindGroup`] kept whole by
/// `ScopeMembers::keep_bind_groups` (`crate::ast::scope_members`), the slot of a `VarDecl` whose right-hand
/// side is a plain variable of the declaring frame. Shared by the class and
/// role plans: see [`CompiledClassDeclPlan::body_bind_source_slots`] and
/// [`CompiledRoleDeclPlan::body_bind_source_slots`].
// Cost: O(b * s), b = the body's bind declarations, s = the frame's lexical slots.
fn body_bind_source_slots<'a>(
    body_stmts: impl Iterator<Item = &'a Stmt>,
    outer_lexical_slots: &[(Symbol, u32)],
) -> Vec<u32> {
    let mut slots = Vec::new();
    for stmt in body_stmts {
        let Stmt::BindGroup(inner) = stmt else {
            continue;
        };
        for stmt in inner {
            let Stmt::VarDecl {
                expr: Expr::Var(source),
                ..
            } = stmt
            else {
                continue;
            };
            let source = Symbol::intern(source);
            if let Some((_, slot)) = outer_lexical_slots.iter().find(|(n, _)| *n == source)
                && !slots.contains(slot)
            {
                slots.push(*slot);
            }
        }
    }
    slots
}

/// `has` declarations nested anywhere below a class body's own statements —
/// in a `sub`/`method`, a control-flow block, a closure, a phaser or a `do`
/// block (#8441: rakudo treats `has` as a compile-time declarator that
/// installs the attribute wherever it lexically sits in the class, regardless
/// of the runtime control flow enclosing it: `class C { method m($go) { if $go
/// { has $.g = 3 } } }` installs `$!g`, with default `3`, on every instance
/// whether or not `$go` is ever true), in source order, as statement
/// references rather than just names (unlike [`collect_nested_has_decl_names`])
/// — unfiltered, so a class-level `our`/`my` nested `has` gets its own `Attr`
/// op too (its `raw` field is `class_body_has_decl`'s only source for it, since
/// `attr_decls` excludes it). The body's own `has` statements are not
/// collected; a nested type or package owns its own attribute scope and is not
/// entered.
// Cost: O(n), n = size of the class body's subtree outside nested types.
pub fn collect_nested_has_decl_stmts<'a>(stmts: &'a [Stmt], out: &mut Vec<&'a Stmt>) {
    let mut scan = NestedHasDecls { out };
    for member in crate::ast::scope_members(stmts) {
        if !matches!(member, Stmt::HasDecl { .. }) {
            crate::ast_visit::Visit::visit_stmt(&mut scan, member);
        }
    }
}

/// The walk of [`collect_nested_has_decl_stmts`].
struct NestedHasDecls<'a, 'o> {
    out: &'o mut Vec<&'a Stmt>,
}

impl<'a> crate::ast_visit::Visit<'a> for NestedHasDecls<'a, '_> {
    fn visit_stmt(&mut self, stmt: &'a Stmt) {
        match stmt {
            Stmt::HasDecl { .. } => self.out.push(stmt),
            // A nested type or package declares its own attributes.
            Stmt::ClassDecl { .. }
            | Stmt::RoleDecl { .. }
            | Stmt::Package { .. }
            | Stmt::PackageRuntimeBody { .. }
            | Stmt::AugmentClass { .. } => {}
            // A BEGIN/CHECK runs while the class is being defined: a `has` it
            // executes attaches itself to the open class (`RuntimeHasDecl`).
            Stmt::Phaser {
                kind: crate::ast::PhaserKind::Begin | crate::ast::PhaserKind::Check,
                ..
            } => {}
            _ => crate::ast_visit::walk_stmt(self, stmt),
        }
    }

    fn visit_expr(&mut self, expr: &'a Expr) {
        // The value form of a BEGIN/CHECK, likewise.
        if !matches!(
            expr,
            Expr::PhaserExpr {
                kind: crate::ast::PhaserKind::Begin | crate::ast::PhaserKind::Check,
                ..
            }
        ) {
            crate::ast_visit::walk_expr(self, expr);
        }
    }
}

fn classify_class_body_stmt(stmt: &Stmt, decl_line: Option<i64>) -> ClassBodyOp {
    match stmt {
        Stmt::Phaser {
            kind: crate::ast::PhaserKind::Leave,
            ..
        } => ClassBodyOp::LeavePhaser {
            chunk: None,
            raw: stmt.clone(),
        },
        Stmt::HasDecl { name, sigil, .. } => ClassBodyOp::Attr {
            name: *name,
            sigil: *sigil,
        },
        Stmt::MethodDecl { .. } => ClassBodyOp::Method,
        Stmt::DoesDecl { name, .. } => ClassBodyOp::Does {
            name: *name,
            args: None,
        },
        Stmt::VarDecl {
            expr: Expr::CodeVar(_),
            name: var_name,
            ..
        } if var_name.starts_with('&') => ClassBodyOp::CodeAlias {
            chunk: None,
            raw: stmt.clone(),
        },
        Stmt::ProtoDecl {
            is_method: true, ..
        } => ClassBodyOp::ProtoMethod {
            chunk: None,
            raw: stmt.clone(),
        },
        Stmt::SubDecl { name, .. } => ClassBodyOp::ClassSub {
            name: *name,
            chunk: None,
            hoist_chunk: None,
            raw: stmt.clone(),
            is_compile_time_phaser: is_compile_time_phaser_stmt(stmt),
        },
        Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } => ClassBodyOp::TokenRule {
            // A class-body token/rule has no enclosing routine `local_map` to
            // resolve captured slots against (see `regex_captures`'s doc
            // comment) — `None` here.
            plan: build_token_decl_plan(stmt, decl_line, None),
        },
        _ => ClassBodyOp::Other {
            chunk: None,
            raw: stmt.clone(),
            may_change_class: is_begin_or_eval_stmt(stmt),
            is_compile_time_phaser: is_compile_time_phaser_stmt(stmt),
        },
    }
}

/// Whether a class-body statement is a `BEGIN` phaser or an `EVAL` call
/// (ADR-0019 D10 follow-up) — see [`ClassBodyOp::Other::may_change_class`].
fn is_begin_or_eval_stmt(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Phaser {
            kind: crate::ast::PhaserKind::Begin,
            ..
        }
    ) || matches!(
        stmt,
        Stmt::Call { name: fn_name, .. }
            if fn_name.as_str() == "EVAL"
    ) || matches!(
        stmt,
        Stmt::Expr(Expr::Call { name: fn_name, .. })
            if fn_name.as_str() == "EVAL"
    )
}

/// Whether a class-body statement is a `BEGIN`/`CHECK` phaser (ADR-0019 D10
/// follow-up) — see [`ClassBodyOp::Other::is_compile_time_phaser`].
fn is_compile_time_phaser_stmt(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Phaser {
            kind: crate::ast::PhaserKind::Begin | crate::ast::PhaserKind::Check,
            ..
        }
    )
}

/// One `does`/`hides`/`is hidden` clause from a role's own body, as a typed
/// plan op (ADR-0019 D7-3) read by position during the role-body walk
/// instead of the runtime string-matching the `__mutsu_role_hides__`/
/// `__mutsu_role_hidden__` marker names the parser encodes as synthetic
/// `Stmt::DoesDecl` statements. One op per `DoesDecl` statement the
/// (`SyntheticBlock`-flattened) body contains, in source order — mirroring
/// `walk_role_body`'s own flatten exactly so the two sides' cursors agree.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct RoleParentOp {
    /// The parent/hidden-class name (unused when `hidden` is set — the
    /// `is hidden` marker names nothing).
    pub name: Symbol,
    /// This op is the `__mutsu_role_hides__` marker: `name` is the class
    /// this role hides (already stripped of the marker prefix).
    pub hides: bool,
    /// This op is the `__mutsu_role_hidden__` marker (`is hidden` on the
    /// role itself).
    pub hidden: bool,
    /// Precompiled bracket-argument chunks for a real `does Role[Args]`
    /// parent (ADR-0019 D4-1's `Stmt::DoesDecl::args`, compiled the same way
    /// as `parent_arg_chunks`). `None` when the bracket content did not
    /// parse as a clean expression list, or there is no bracket — the
    /// consumer falls back to the string path exactly as the class-header
    /// site (D4-3) does.
    pub args: Option<Vec<DeclTraitArg>>,
    /// This parent came from `is Parent` on the role header, not from `does
    /// Parent`. An unknown `is` name is a custom `trait_mod:<is>` trait and is
    /// deferred to trait dispatch; an unknown `does` name stays the
    /// `Unknown role:` error it has always been (#8100).
    pub from_is: bool,
}

/// One role-body statement, typed (ADR-0019 D7-4) — the role-side twin of
/// [`ClassBodyOp`], and since D9 the sole driver of `walk_role_body`.
/// Deliberately narrower than `ClassBodyOp`: a role body has no nested-sub
/// `has` collection and no `ClassSub`/`CodeAlias`/`ProtoMethod`/`LeavePhaser`
/// arms (those class-only statement kinds fall through to `Deferred` in a
/// role body, exactly as `walk_role_body`'s own catch-all treats them), and
/// carries no compiled chunk itself — deferred-statement chunk compilation
/// is `RoleDef::deferred_body`'s own `DeferredBodyOp` (ADR-0019 D8), a
/// separate type built from this one's `Deferred` ops.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum RoleBodyOp {
    /// A top-level `has` declaration. Its typed descriptor lives in
    /// `attr_decls`, keyed by this same name — `compile_role_attr_decls` has
    /// always covered a role-level `our`/`my` attribute too, so no
    /// raw-statement fallback is needed here (ADR-0019 D10; see
    /// `role_body_has_decl`).
    Attr { name: Symbol, sigil: char },
    /// A `method`/`submethod` declaration. Advances the existing
    /// `method_name_chunks`/`method_decls` position cursor.
    Method,
    /// A `does`/`hides`/`is hidden` clause. Its typed descriptor lives in
    /// `parent_ops`, read by position via `parent_op_idx`.
    Parent,
    /// Everything else: the `__mutsu_stub_die`/`__mutsu_stub_warn` stub
    /// marker call (`is_stub` already covers this as a plan fact — see
    /// `role_body_is_stub`), `SetLine` source-line markers, and every
    /// statement `walk_role_body` defers to run at composition time (see
    /// `RoleDef::deferred_body`/`DeferredBodyOp`). Boxed: unlike `ClassBodyOp` (whose other
    /// variants also carry a same-size `Stmt`, keeping the largest/
    /// second-largest gap small), `Attr`/`Method`/`Parent` here are all
    /// marker-sized, so an unboxed `Stmt` would trip
    /// `clippy::large_enum_variant`.
    Deferred {
        #[bincode(with_serde)]
        raw: Box<Stmt>,
        /// Whether `raw` is itself the `__mutsu_stub_die`/`__mutsu_stub_warn`
        /// stub-marker call (ADR-0019 D10 follow-up), precomputed here so
        /// `walk_role_body` reads a flag instead of re-matching `raw`'s
        /// shape at registration time.
        is_stub_marker: bool,
    },
}

/// Lower a role body into its ordered, typed op mirror (ADR-0019 D7-4),
/// matching `walk_role_body`'s own dispatch loop exactly: the body's scope
/// members, with a bind group kept whole as in [`class_body_plan`] (a deferred
/// statement runs on its own, so a split group loses its bind context; roles
/// have no nested-sub `has` collection — `walk_role_body`'s own comment
/// confirms it), classifying each statement the same way the runtime match
/// does.
pub fn role_body_plan(body: &[Stmt]) -> Vec<RoleBodyOp> {
    crate::ast::scope_members(body)
        .keep_bind_groups()
        .map(classify_role_body_stmt)
        .collect()
}

fn classify_role_body_stmt(stmt: &Stmt) -> RoleBodyOp {
    match stmt {
        Stmt::HasDecl { name, sigil, .. } => RoleBodyOp::Attr {
            name: *name,
            sigil: *sigil,
        },
        Stmt::MethodDecl { .. } => RoleBodyOp::Method,
        Stmt::DoesDecl { .. } => RoleBodyOp::Parent,
        _ => {
            let mut raw = stmt.clone();
            // A role body runs once per composition, which instantiates its
            // declarations under the role's own names: a `my package` there
            // is the role's, not one declaration with a storage name of its
            // own (#17477).
            if let Stmt::Package {
                is_my: true,
                decl_id,
                ..
            } = &mut raw
            {
                *decl_id = 0;
            }
            RoleBodyOp::Deferred {
                is_stub_marker: is_stub_marker_stmt(stmt),
                raw: Box::new(raw),
            }
        }
    }
}

/// Whether `stmt` is the `__mutsu_stub_die`/`__mutsu_stub_warn` stub-marker
/// call the parser synthesizes for a stubbed role/method body (ADR-0019 D10
/// follow-up). See [`RoleBodyOp::Deferred::is_stub_marker`].
fn is_stub_marker_stmt(stmt: &Stmt) -> bool {
    matches!(
        stmt,
        Stmt::Expr(Expr::Call { name, .. })
            if crate::ast::stub::is_marker(name.as_str())
    )
}

/// How a deferred role-body statement's package resolves at composition
/// time (ADR-0019 D8-1), mirroring `run_composed_role_deferred_body`'s
/// `is_type_decl`/`is_regex_decl` classification.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum DeferredBodyOpKind {
    /// A nested `class`/`role`/`enum` declaration — registers under the
    /// role's OWN package at composition time.
    TypeDecl,
    /// A `token`/`rule`/`regex` declaration — registers under the
    /// COMPOSING class's package, which is not known until composition;
    /// excluded from the compiled-chunk cutover, the same ADR-0009
    /// carve-out D6/D9 apply to class-body token/rule statements.
    TokenRule,
    /// Everything else — runs with whatever package was ambient when
    /// composition started.
    Plain,
    /// A `BEGIN` written directly in the body: it runs once, while the role
    /// is declared, in the role's own package, never per composition
    /// (#21001).
    Begin,
}

/// One deferred role-body statement, precompiled (ADR-0019 D8-1). Every
/// composition entry point runs these ops (ADR-0019 D8-2) instead of
/// re-parsing/re-lowering the raw statement per statement on every
/// composition. Reuses [`RoleBodyOp::Deferred`]'s raw statements as input —
/// see [`deferred_body_ops`](CompiledRoleDeclPlan::deferred_body_ops).
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct DeferredBodyOp {
    pub kind: DeferredBodyOpKind,
    /// `Some` for `Begin`, compiled in the role's own package, where it runs
    /// at declaration (#21001), and for `TypeDecl`: a nested `class`/`role` in a role body
    /// always registers under the role's OWN package regardless of the
    /// composition call site, so precompiling against that fixed package is
    /// verified-correct (ADR-0019 D8-2's V1 check: a parametric role's
    /// nested class referencing a type parameter, composed at two different
    /// type arguments). `None` for `TokenRule` (composing-class package,
    /// unknown until composition) and for `Plain` (the AMBIENT package at
    /// the composition call site, also unknown until composition —
    /// freezing it to the role's own package broke `my package G { class A
    /// is Array[T] {} }`'s `G::A` qualification the V1 check caught; see
    /// `compile_role_deferred_body`'s doc comment) — both fall back to
    /// `raw`/`run_block_raw`, which recompiles under the interpreter's
    /// actual ambient package at that specific composition.
    pub chunk: Option<CompiledDeclExpr>,
    /// The name this statement declares as a plain (non-`our`,
    /// non-`dynamic`) lexical `VarDecl`, replacing
    /// `run_composed_role_deferred_body`'s own re-scan of every deferred
    /// statement for this same fact. Empty for every other statement kind.
    pub declared_vars: Vec<Symbol>,
    #[bincode(with_serde)]
    pub raw: Stmt,
    /// `Some` only for `TokenRule`: the `SetLine` marker immediately
    /// preceding this declaration in the role body, for `Code.line`/
    /// `Code.file` (see `CompiledTokenDeclPlan::source_line`, which this
    /// mirrors). A `TokenRule` op's `chunk` stays `None` above because the
    /// COMPOSING package is unknown at role-declaration time, but the line
    /// is a role-declaration-time fact regardless of who composes the role,
    /// so it is captured here rather than lost the way `chunk` is.
    pub source_line: Option<i64>,
    /// `TokenRule` only: the declaration's `"..."` qq thunk chunks — see
    /// [`CompiledTokenDeclPlan::qq_thunk_chunks`]. Empty for every other kind.
    pub qq_thunk_chunks: Vec<(Symbol, CompiledDeclExpr)>,
}

pub fn classify_deferred_body_op_kind(stmt: &Stmt) -> DeferredBodyOpKind {
    match stmt {
        // An enum is a nested type like a class: it registers under the
        // role's package whoever composes the role, so every composition
        // shares the one `R::E` type (#9654).
        Stmt::ClassDecl { .. } | Stmt::RoleDecl { .. } | Stmt::EnumDecl { .. } => {
            DeferredBodyOpKind::TypeDecl
        }
        Stmt::TokenDecl { .. } | Stmt::RuleDecl { .. } => DeferredBodyOpKind::TokenRule,
        Stmt::Phaser {
            kind: crate::ast::PhaserKind::Begin,
            ..
        } => DeferredBodyOpKind::Begin,
        _ => DeferredBodyOpKind::Plain,
    }
}

/// The plain lexicals a deferred role-body statement declares: a `VarDecl`,
/// or the ones in a bind group [`role_body_plan`] keeps whole, or the ones a
/// phaser declares into the body (`INIT my Lock $setup-lock .= new;` in
/// upstream NativeCall's `Native` role).
// Cost: O(n), n = number of statements in `stmt`'s group and phaser bodies.
pub fn deferred_body_op_declared_vars(stmt: &Stmt) -> Vec<Symbol> {
    let mut out = Vec::new();
    // A phaser's body is one more statement list of this scope, so it joins
    // the work list rather than being walked separately.
    let mut pending: Vec<&[Stmt]> = vec![std::slice::from_ref(stmt)];
    while let Some(stmts) = pending.pop() {
        for s in crate::ast::scope_members(stmts) {
            match s {
                Stmt::VarDecl {
                    name,
                    is_our: false,
                    is_dynamic: false,
                    ..
                } => out.push(Symbol::intern(name)),
                Stmt::Phaser { body, .. } => pending.push(body),
                // A nested `my role` binds its bare name in the body scope like a
                // `my` variable; keep it so two roles' same-named nested roles stay
                // apart after composition (#12773).
                Stmt::RoleDecl { name, .. } => out.push(*name),
                _ => {}
            }
        }
    }
    out
}

#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledRoleDeclPlan {
    pub name: Symbol,
    /// The compiler has already made this declaration name absolute.
    pub name_is_prequalified: bool,
    pub type_params: Vec<String>,
    #[bincode(with_serde)]
    pub type_param_defs: Vec<ParamDef>,
    pub is_export: bool,
    pub export_tags: Vec<String>,
    pub is_rw: bool,
    /// A `my role`: stored under its declaration-site storage name.
    pub is_lexical: bool,
    pub language_version: String,
    /// The `EXPORTHOW` declarator keyword (`ast::PackageMarks::declarator`).
    pub declarator: Option<String>,
    /// `ast::PackageMarks::source_compound_name`.
    pub source_compound_name: Option<String>,
    pub custom_traits: Vec<(String, Option<DeclTraitArg>)>,
    /// Which registration this plan is for (see [`crate::ast::DeclPass`]).
    pub pass: crate::ast::DeclPass,
    /// Attribute names this role declares in its own body (ADR-0019 D2a),
    /// precomputed at plan lowering instead of `walk_role_body`'s pre-scan
    /// pass re-deriving it on every registration.
    pub own_attribute_names: Vec<Symbol>,
    /// Module names the body `use`s/`need`s/`import`s (ADR-0019 D2a),
    /// precomputed alongside `own_attribute_names`.
    pub body_used_modules: Vec<String>,
    /// Types the body declares itself (`my enum`, `my class`, ...)
    /// (ADR-0019 D2a), precomputed alongside `own_attribute_names`.
    pub body_declared_types: Vec<String>,
    /// Precompiled typed descriptor for each attribute the role declares in
    /// its own body (ADR-0019 D2b remainder/D2c-4), keyed by attribute name
    /// — see `CompiledClassDeclPlan::attr_decls`. Its `is default(...)`/
    /// `default`/`where_constraint` chunks are precompiled the same way the
    /// class side's are: a role attribute default referencing the role's
    /// type parameters (`is default(T)`) binds them as ordinary env
    /// variables before evaluation, not via AST substitution, so one
    /// compile-time chunk is sound across every composing class.
    pub attr_decls: Vec<(Symbol, CompiledAttrDecl)>,
    /// Lexicals visible in the enclosing frame at this declaration site.
    /// The role twin of `CompiledClassDeclPlan::method_outer_lexical_slots`:
    /// a role declared in a routine body has methods that close over that
    /// routine's `my` variables, which live only in its local slots.
    pub method_outer_lexical_slots: Vec<(Symbol, u32)>,
    /// Precompiled runtime-resolved-name chunk for each top-level `method`/
    /// `submethod` declaration in the body (ADR-0019 D3-1). See
    /// `CompiledClassDeclPlan::method_name_chunks`.
    pub method_name_chunks: Vec<Option<CompiledDeclExpr>>,
    /// Precompiled typed mirror of each top-level `method`/`submethod`
    /// declaration in the body (ADR-0019 D3-7). See
    /// `CompiledClassDeclPlan::method_decls`.
    pub method_decls: Vec<CompiledMethodDecl>,
    /// Whether the role body is a stub declaration (ADR-0019 D7-1/D9-1),
    /// precomputed at plan lowering instead of `register_role_decl`
    /// re-walking the body every registration.
    pub is_stub: bool,
    /// The first our-scoped declaration kind (`"class"`, `"variable"`, ...)
    /// found in the role body, if any (ADR-0019 D7-1/D9-1); `None` when the
    /// body has no violation. Precomputed at plan lowering instead of
    /// `check_role_body_our_scoped_decls` re-walking the body every
    /// registration; `register_role_decl` raises
    /// `X::Declaration::OurScopeInRole` from this fact.
    pub our_scope_violation: Option<crate::static_str::StaticStr>,
    /// Typed `does`/`hides`/`is hidden` ops for this role's own body
    /// (ADR-0019 D7-3), one per `DoesDecl` statement in source order; see
    /// [`RoleParentOp`].
    pub parent_ops: Vec<RoleParentOp>,
    /// Ordered, typed mirror of the (scope-member flattened) role body
    /// (ADR-0019 D7-4), one op per statement — the sole driver of
    /// `walk_role_body`'s dispatch loop since D9. See [`RoleBodyOp`].
    pub body_plan: Vec<RoleBodyOp>,
    /// Precompiled per-statement chunk for each deferred (non-attribute,
    /// non-method, non-`does`) statement in the role body (ADR-0019 D8-1),
    /// derived from `body_plan`'s `Deferred` ops. `register_role_decl`
    /// copies this onto `RoleDef::deferred_body`, the authoritative
    /// execution path every composition entry point runs (ADR-0019 D8-2).
    /// See [`DeferredBodyOp`].
    pub deferred_body_ops: Vec<DeferredBodyOp>,
    /// The declaring frame's local slots the role's deferred body names: a
    /// role-body `:=` declaration's source (`role R { my $w := $z }`, `my \x
    /// := $z`) and every other outer lexical it reads or writes (`role R {
    /// $count++ }`, ADR-12529 §3 slice 34), a subset of
    /// `method_outer_lexical_slots`. The deferred body runs only at
    /// composition, as a separate chunk that reaches `$z` by name, so the
    /// role registration boxes each of these into a shared cell (slot and
    /// env alike) at declaration time; the composition-time bind then adopts
    /// that cell instead of snapshotting the value (#11087).
    pub body_bind_source_slots: Vec<u32>,
    /// This role declaration's identity, minted once here at plan-lowering
    /// (compile) time rather than freshly on every runtime execution of the
    /// registration op. A role body inside a repeatedly-invoked sub/block
    /// re-registers on every call (Rakudo re-runs role composition/attribute
    /// setup each time too), but the role's *identity* — used to key a
    /// `but`/`does` mixin's `.WHAT` (see `mixin_composition_key`) — must stay
    /// stable across those re-registrations, matching Rakudo's declaration-
    /// site-stable identity for both named and anonymous roles. Minting a
    /// fresh id per plan (not per registration) still gives two textually
    /// distinct `my role A {}` declarations in different scopes distinct
    /// ids, since each is its own AST node / plan entry.
    pub role_id: u64,
    /// `Stmt::RoleDecl::decl_id`: the parse-time declaration-site id a
    /// `my role` mangles into its registry storage name (ADR-0047 P1).
    pub decl_id: u64,
}

/// A package-level `proto sub`/`proto rule`/`proto token` declaration lowered
/// at compile time (ADR-0019 C8). The `{*}` placeholder in a non-trivial body
/// is rewritten to a `__PROTO_DISPATCH__()` call and compiled once, here,
/// instead of being rewritten and OTF-compiled on every call.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledProtoDeclPlan {
    pub name: Symbol,
    pub params: Vec<String>,
    #[bincode(with_serde)]
    pub param_defs: Vec<ParamDef>,
    pub return_type: Option<String>,
    pub is_export: bool,
    /// Tags on `is export(:TAG1, :TAG2)`; empty means untagged (DEFAULT).
    pub export_tags: Vec<String>,
    pub custom_traits: Vec<String>,
    /// Which registration this plan is for (see [`crate::ast::DeclPass`]).
    pub pass: crate::ast::DeclPass,
    pub trait_args: Vec<Option<DeclTraitArg>>,
    /// True for `proto method`/`proto submethod`: such a proto never
    /// registers at the package level (its `{*}` dispatches over the type's
    /// method table, Phase D territory), so `compiled_routine_key` is always
    /// `None` for it.
    pub is_method: bool,
    pub is_our: bool,
    /// Compatibility payload, mirroring `CompiledRoleDeclPlan::legacy_body`:
    /// a registered `FunctionDef` still needs the raw (un-rewritten) body for
    /// the pure-interpreter fallback (`call_proto_function`, reached from the
    /// user-operator dispatch fallback) and for judging triviality
    /// (`vm_resolve_trivial_proto_candidate`). Dropping it is a later box,
    /// not this one.
    #[bincode(with_serde)]
    pub legacy_body: Vec<Stmt>,
    /// Stable key of the bytecode compiled for the `{*}`-rewritten body.
    /// `None` for a trivial proto (an empty body, or a body that is just a
    /// bare `{*}`), which dispatches implicitly and has no candidate body of
    /// its own to compile, and for a method proto (`is_method`).
    pub compiled_routine_key: Option<Symbol>,
    /// The declaration's site (ADR-20879 R1): the run's registration adds
    /// the dispatchees a parse-time `BEGIN` left on its static prototype.
    #[bincode(with_serde)]
    pub site: crate::ast::parsed::RoutineSite,
}

/// A `token`/`rule` declaration plan (ADR-0019 F7). Unlike `CompiledSubDeclPlan`, a
/// token/rule body is never bytecode-compiled — that stays interpreter-executed by
/// design (ADR-0009's regex/grammar execution model) — so `raw_body` is kept as an
/// opaque payload rather than a `compiled_routine_key`, mirroring
/// `CompiledProtoDeclPlan::legacy_body`'s own precedent for the same reason.
///
/// `Stmt::TokenDecl`'s `is_our` is carried (`is_our`, the package stash
/// member an `our token` adds), and so is its `is_my` (`is_my`: a class or
/// grammar body's `my token` is lexical, not a method of the package).
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct CompiledTokenDeclPlan {
    pub name: Symbol,
    pub params: Vec<String>,
    #[bincode(with_serde)]
    pub param_defs: Vec<ParamDef>,
    pub multi: bool,
    #[bincode(with_serde)]
    pub raw_body: Vec<Stmt>,
    /// The declarator keyword's source line (`Code.line`/`Code.file`), fed
    /// into the registered `FunctionDef`. Unlike `Sub`/`Method` (whose line
    /// rides on their own compiled body), a token/rule has no compiled body
    /// at all (ADR-0009), so this is the only place to carry it: a
    /// `SetLine`-tracking scan over the enclosing statement list, done by
    /// `CompiledCode::add_token_decl_plan` (top level) and `class_body_plan`
    /// (class body) — never read off `stmt` itself, which carries no line of
    /// its own. `None` when no `SetLine` preceded this declaration (e.g. a
    /// role's deferred body, recompiled standalone at composition time with
    /// no line history — see `run_composed_role_deferred_body`).
    pub source_line: Option<i64>,
    /// `token foo is export` — the registered Regex is also recorded as an
    /// export of the enclosing package, so `use`-ing the module imports `&foo`.
    pub is_export: bool,
    /// Tags named by `is export(:TAG)`; `["DEFAULT"]` for a bare `is export`.
    pub export_tags: Vec<String>,
    /// `our token foo`: the rule is also a member `&foo` of its package's
    /// stash (`Grammar::<&foo>`), as an `our sub` is.
    pub is_our: bool,
    /// `my token foo` / `my rule foo` / `my regex foo`. In a class or grammar
    /// body the rule is lexical to the body: it is no method of the package
    /// (`.^methods`, `G.foo`, `<G::foo>` do not see it), but an unqualified
    /// `<foo>` in the package's rules calls it, as rakudo's lexical `&foo`.
    pub is_my: bool,
    /// The lexicals the declaration's embedded regex value must close over
    /// (name, defining-frame local slot or [`NOT_A_LOCAL`]), mirroring
    /// `OpCode::LoadRegexClosure`'s own `captures` field — see
    /// `Compiler::regex_literal_closure_captures`. A `token`/`rule` body is
    /// never compiled through `compile_expr` (ADR-0009: it stays a raw
    /// `Stmt::Expr(Expr::Literal(regex value))`), so it never reaches the
    /// ordinary `LoadRegexClosure` emission that a `/regex/` literal gets —
    /// without this, an interpolated name like `<{$x}>` is silently dropped
    /// once the token/rule outlives the frame that declared it (issue #8662).
    /// `None` for a class-body token/rule (`classify_class_body_stmt` has no
    /// enclosing routine's `local_map` to resolve slots against) and for a
    /// declaration with no resolvable interpolated name.
    pub regex_captures: Option<std::sync::Arc<Vec<(Symbol, u32)>>>,
    /// A class-body declaration's interpolating `"..."` atoms
    /// (`crate::regex_qq_atoms`): (`MetaNs::RegexQq` key, a chunk that
    /// builds the atom's qq thunk). A class body has no local slots to
    /// compile the thunks into (the top-level path adds them to
    /// `regex_captures` instead), so registration runs these chunks and puts
    /// the thunks on the body's regex value. Empty everywhere else.
    pub qq_thunk_chunks: Vec<(Symbol, CompiledDeclExpr)>,
    /// The declaration's user `is` traits, with their arguments.
    #[bincode(with_serde)]
    pub custom_traits: Vec<(String, Option<Expr>)>,
}

/// Build a [`CompiledTokenDeclPlan`] from a `Stmt::TokenDecl`/`RuleDecl`.
/// Shared by `CompiledCode::add_token_decl_plan` (the top-level
/// `RegisterDecl(Token)` path, ADR-0019 F7 slice 1) and
/// `classify_class_body_stmt` (`ClassBodyOp::TokenRule`, slice 2) — a pure
/// function of the raw statement plus a precomputed source line and its
/// caller-resolved closure captures, needing no further compiler state,
/// since a token/rule declaration has no computed name/trait to compile.
fn build_token_decl_plan(
    stmt: &Stmt,
    source_line: Option<i64>,
    regex_captures: Option<std::sync::Arc<Vec<(Symbol, u32)>>>,
) -> CompiledTokenDeclPlan {
    let (name, params, param_defs, body, multi) = match stmt {
        Stmt::TokenDecl {
            name,
            params,
            param_defs,
            body,
            multi,
            ..
        }
        | Stmt::RuleDecl {
            name,
            params,
            param_defs,
            body,
            multi,
            ..
        } => (name, params, param_defs, body, *multi),
        _ => panic!("build_token_decl_plan expects TokenDecl/RuleDecl"),
    };
    let (is_export, export_tags, is_our, is_my, custom_traits) = match stmt {
        Stmt::TokenDecl {
            is_export,
            export_tags,
            is_our,
            is_my,
            custom_traits,
            ..
        }
        | Stmt::RuleDecl {
            is_export,
            export_tags,
            is_our,
            is_my,
            custom_traits,
            ..
        } => (
            *is_export,
            export_tags.clone(),
            *is_our,
            *is_my,
            custom_traits,
        ),
        _ => unreachable!("build_token_decl_plan expects TokenDecl/RuleDecl"),
    };
    CompiledTokenDeclPlan {
        name: *name,
        params: params.clone(),
        param_defs: param_defs.clone(),
        multi,
        raw_body: body.clone(),
        source_line,
        is_export,
        export_tags,
        is_our,
        is_my,
        regex_captures,
        qq_thunk_chunks: Vec::new(),
        custom_traits: custom_traits.clone(),
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum CompiledDeclPlanRef {
    Sub(u32),
    Class(u32),
    Role(u32),
    Proto(u32),
    /// A `proto token`/`proto rule` LTM marker (`Stmt::ProtoToken`): an index
    /// into `proto_token_plans` (its name and signature; no body or traits).
    ProtoToken(u32),
    Token(u32),
}

/// One binding of an enclosing compilation frame that a nested body reaches
/// through `OUTER::` past a shadowing declaration (see
/// [`CompiledCode::outer_captures`]).
#[derive(Debug, Clone, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct OuterCapture {
    /// The env key the binding's shared cell travels under
    /// (`__mutsu_outer::<scope>:<name>`), unique per binding.
    pub key: String,
    /// The binding's own name as its scope frame records it (`x`, `@a`).
    pub name: String,
    /// The index of the declaring scope in the full lexical scope chain.
    pub scope: usize,
    /// The nested body rebinds it (`$OUTER::x := $y`), so the declaring slot
    /// needs a binding cell rather than a plain container cell.
    pub rebinds: bool,
}

/// [`CompiledCode::local_read_plain`]'s memo values (#19286).
const LOCAL_READ_NOT_PLAIN: u8 = 0;
const LOCAL_READ_PLAIN_SCALAR: u8 = 1;
const LOCAL_READ_PLAIN_AGGREGATE: u8 = 2;
/// A plain aggregate that is also a plain user `@` lexical this chunk declares,
/// not `our` or `state`: the static half of the lean element store (#19285).
const LOCAL_READ_PLAIN_USER_ARRAY: u8 = 3;
/// The `%` twin of [`LOCAL_READ_PLAIN_USER_ARRAY`].
const LOCAL_READ_PLAIN_USER_HASH: u8 = 4;
/// A plain scalar that is also a sigilless parameter sharing its name with a
/// captured outer lexical (forced free var): `local_read_plain`, but not
/// `local_read_front_plain`, since `GetLocal` reads such a slot deitemized.
const LOCAL_READ_PLAIN_SCALAR_PARAM_SHADOW: u8 = 5;

#[derive(Debug, Clone)]
pub struct CompiledCode {
    pub ops: Vec<OpCode>,
    /// Memoized [`Self::frame_needs`].
    pub frame_needs_memo: frame_needs::FrameNeedsMemo,
    /// Static ip -> source line table, parallel to `ops` (0 = unknown). Replaces
    /// the former per-statement `SetSourceLine` opcode: the line an instruction
    /// belongs to is compile-time data, so it does not need a dispatched
    /// instruction to carry it. The VM reads it with `line_at()` at the points
    /// that can *observe* a line (call/reentry boundaries, error and warning
    /// raise sites) instead of maintaining `cur_source_line` on every statement.
    ///
    /// The top two bits ([`Self::BARE_ARGS_SITE`]) are a second static fact about a
    /// method-call instruction, kept here because the call boundary reads this
    /// entry anyway.
    pub op_lines: Vec<u32>,
    /// The compilation unit `op_lines` belongs to (ADR-0106 Slice 0): the file
    /// whose lines those are. `op_lines` alone answers "instruction 412 is line
    /// 89" but not "…of which file", which left every consumer of a bytecode
    /// location reaching for one of three *runtime* sources for a fact known at
    /// compile time — a `?FILE` env probe
    /// (`crate::runtime::Interpreter::current_source_file`), the per-frame
    /// `RoutineFrame { file, def_file }`, or [`CompiledFunction::source_file`].
    /// None of those is addressable from `(chunk, ip)` alone.
    ///
    /// Distinct from [`Self::source_line`], which is this chunk's own
    /// *declaration* line rather than a per-ip location. Stamped at
    /// construction from [`crate::unit_source_file::current`], so every chunk a
    /// compile produces carries it — including nested closure bodies and
    /// declaration-expression chunks; `None` only for a chunk built outside any
    /// compile (a hand-built chunk, a `#[test]` helper). See
    /// [`Self::location_at`].
    pub source_file: Option<Symbol>,
    /// The package a routine or closure body is declared in (its
    /// `$?PACKAGE`), stamped when the body is compiled; `None` for a unit's
    /// mainline and other chunks. `CLIENT::` tells the calling code by it,
    /// including a block that pushes no routine frame (#18845).
    pub package: Option<Symbol>,
    /// Compile-time cursor: the source line attached to every op emitted from
    /// now on (set by the `Stmt::SetLine` marker). Not used at runtime.
    pub emit_line: u32,
    pub constants: Vec<Value>,
    /// Reverse index over `constants` for pool dedup (ADR-0006 §2.4): the same
    /// literal or name string emitted at N sites shares one slot instead of
    /// pushing N copies. Compile-time only — `finalize()` drops it once the
    /// chunk stops growing, so it costs no memory in the executed code.
    pub const_index: rustc_hash::FxHashMap<ConstKey, u32>,
    /// The shared copy an inline CATCH/CONTROL handler entry runs from; see
    /// [`CompiledCode::shared_snapshot`]. Empty until a region needs it.
    pub handler_snapshot: crate::opcode_sites::CodeSnapshot,
    pub stmt_pool: Vec<Stmt>,
    /// Typed declaration plans consumed through `RegisterDecl`. Unlike `stmt_pool`, every entry is
    /// known to be a sub declaration, so the VM does not inspect or execute a source statement.
    pub sub_decl_plans: Vec<CompiledSubDeclPlan>,
    pub class_decl_plans: Vec<CompiledClassDeclPlan>,
    pub role_decl_plans: Vec<CompiledRoleDeclPlan>,
    pub proto_decl_plans: Vec<CompiledProtoDeclPlan>,
    /// `token`/`rule` declaration plans (ADR-0019 F7), mirroring
    /// `proto_decl_plans`'s own shape.
    pub token_decl_plans: Vec<CompiledTokenDeclPlan>,
    /// `proto token`/`proto rule` markers: the name and the proto's signature.
    pub proto_token_plans: Vec<(Symbol, Vec<ParamDef>)>,
    /// The single declaration-registration operand pool. `RegisterDecl(i)` selects one tagged
    /// typed plan here; declaration-specific metadata stays out of the hot opcode enum.
    pub decl_plans: Vec<CompiledDeclPlanRef>,
    /// ADR-0110 §3.3: the compile-time-resolved TRIR call sites this chunk
    /// contains, indexed by [`OpCode::CallTrir`]'s operand.
    pub trir_call_sites: Vec<crate::trir_ir::TrCallSite>,
    /// The typed reduction operators this chunk contains, indexed by
    /// [`OpCode::Reduction`]'s operand. A reduction's operator shape is fixed
    /// by the source text, so it is decoded once here instead of being
    /// re-parsed out of a pooled string on every execution — see
    /// [`crate::compiled_operator`].
    pub reduction_specs: Vec<crate::compiled_operator::ReductionSpec>,
    pub locals: Vec<String>,
    /// Pre-interned Symbol for each local name. Avoids Symbol::intern()
    /// on every env sync in hot paths.
    pub locals_sym: Vec<Symbol>,
    /// One [`crate::binding_desc::BindingDesc`] per entry of `locals`, same
    /// index: the pre-interned `__mutsu_sigilless_alias::<name>` /
    /// `__mutsu_sigilless_readonly::<name>` / `__mutsu_deleted_index::<name>`
    /// env keys, and the two name-derived bitmap facts `plain_local` /
    /// `simple_scalar_local` used by the scalar store fast path.
    ///
    /// ADR-0097 slice 1: this used to be seven parallel vectors, one per
    /// campaign that needed a new per-slot fact — see
    /// [`crate::binding_desc`]'s module doc for why they were folded into one.
    /// Access through [`CompiledCode::alias_sym`] and its siblings, or
    /// [`CompiledCode::is_plain_local`] / [`CompiledCode::simple_scalar_local_desc`],
    /// never through this field directly.
    pub binding_descs: Vec<crate::binding_desc::BindingDesc>,
    /// Compile-time scaffolding: the type constraint each declared *name* in
    /// this chunk settles, folded into
    /// [`crate::binding_desc::BindingDesc::declared_constraint`] by
    /// [`Self::compute_locals_sym`] and dropped there.
    ///
    /// Keyed by name rather than by slot because the declaration emits its
    /// `SetVarType*` **before** the store that allocates the slot
    /// (`Compiler::emit_set_var_type_op` runs first so an initializer is
    /// already checked against the constraint), so at the point the constraint
    /// is known there is often no slot to hang it on yet. One name is one slot
    /// in the default build — a nested `my $x` reuses the outer slot
    /// (`Compiler::declare_local`) — which is also why a name that collects two
    /// *different* constraints must poison rather than overwrite.
    pub pending_declared_constraints:
        rustc_hash::FxHashMap<String, crate::binding_desc::PendingDeclaredConstraint>,
    /// Maps local slot indices to persistent state keys for `state` variables.
    pub state_locals: Vec<(usize, Symbol)>,
    /// Maps local slot indices to qualified package names for `our` variables.
    /// Used by BlockScope restoration to sync local slots from their global values.
    pub our_locals: Vec<(usize, String)>,
    /// Names this chunk *binds as parameters* through a by-name store rather than
    /// a local slot — today the multi-parameter `for` head (`for %h.kv -> $k, $v`),
    /// whose binds the compiler desugars to plain assignments at the top of the
    /// loop body (`build_for_bind_stmts`).
    ///
    /// Such a name is declared by the loop signature, but nothing in the emitted
    /// `SetGlobal` says so, which made `use strict` reject the bind itself as a
    /// write to an undeclared variable. Recorded here (compile-time data, read
    /// only on the cold strict-check path) instead of spending an extra opcode
    /// per parameter per iteration to carry the fact at runtime.
    pub param_bind_names: Vec<String>,
    /// Scalar locals declared with a `:=` bind (`my $x := EXPR`). Such a binding
    /// is immutable — the local is never reassigned — so its captured snapshot in
    /// a closure can never go stale, even when the local is also handed to a call
    /// (which would otherwise veto it from `authoritative_free_vars` for fear of an
    /// `is rw` writeback). See the `own_call_arg_sources` exception in
    /// `compute_free_vars`.
    pub scalar_bind_locals: Vec<Symbol>,
    /// Compiler-authoritative positional-parameter → local-slot mapping, in the
    /// order `precompute_param_local_slots` expects (positional `param_defs`, or
    /// `params` when `param_defs` is empty). Baked at emit time from the
    /// compiler's `local_map` so `CompiledFunction::precompute_param_local_slots`
    /// does not have to re-resolve parameter names by searching `locals` (§1.5:
    /// remove name→slot runtime resolution). Empty when the compiler did not
    /// record it (e.g. hand-built `CompiledCode::new()` chunks), in which case
    /// precompute falls back to the by-name search.
    pub param_local_slots: Vec<u32>,
    /// Every name this code declares as a SIGNATURE PARAMETER (routine, method,
    /// or pointy block), interned. Unlike [`Self::param_local_slots`] this covers
    /// named and destructured sub-signature parameters too, and it is keyed on
    /// the name rather than the slot, because its consumer asks a name question:
    /// is this own local a binding the *caller* creates fresh on every
    /// invocation? Populated by `Compiler::declare_param`, the single entry point
    /// for parameter declaration. Empty for hand-built chunks.
    ///
    /// Consumer: `box_captured_lexicals` must not publish a parameter's shared
    /// cell into the NAME-KEYED cross-thread `shared_vars` lane — see the
    /// `needs_cell_unvouched_locals` doc comment.
    pub param_locals: rustc_hash::FxHashSet<Symbol>,
    /// The `&`-sigiled signature parameters (`&p`) bound without `is copy`,
    /// `is rw` or `is raw`. Such a binding is readonly for the life of the
    /// invocation -- nothing can rebind or assign it -- so a closure created
    /// here may capture its value by snapshot: `capture_upvalues` freezes it
    /// into the upvalue array, and the closure's `&p(...)` calls it by index
    /// (`OpCode::CallOnCodeVar::upvalue`) instead of resolving the name
    /// (ADR-12529 §2.1). Populated with `param_locals`; empty for hand-built
    /// chunks.
    pub readonly_code_params: rustc_hash::FxHashSet<Symbol>,
    /// The readonly `for` loop parameters (`-> $t`, no `is rw`/`is copy`/
    /// `is raw`, not `<->`, never `:=`-rebound, never passed as a container)
    /// whose name no other local of this code shares. Within one iteration
    /// nothing can rebind or assign such a binding, so a closure created in
    /// that iteration may freeze its value as `readonly_code_params` does
    /// (`capture_upvalues`), instead of reading the name back from the env on
    /// every `GetUpvalue` (#19406). Per iteration only: unlike
    /// `readonly_code_params`, the binding changes between iterations, so
    /// nothing that outlives an iteration (`vm_lexsub_aliases`) may rely on it.
    /// Filled by `compute_needs_env_sync` from
    /// `readonly_loop_param_candidates`.
    pub readonly_loop_params: rustc_hash::FxHashSet<Symbol>,
    /// The `@`/`%` locals whose binding nothing can change after their
    /// declaration (or parameter binding): a closure created here may capture
    /// the container itself, as `readonly_code_params` does for `&`/`$`
    /// parameters (ADR-12529 §2.1, #19693). The container is still mutable;
    /// every in-place write reaches the captured handle. Filled by
    /// `compute_fixed_container_locals`.
    pub fixed_container_locals: rustc_hash::FxHashSet<Symbol>,
    /// Compile-time scratch for `readonly_loop_params`: each readonly loop
    /// parameter's name and slot, recorded when the loop is compiled and
    /// filtered once the chunk's locals and ops are final.
    pub readonly_loop_param_candidates: Vec<(Symbol, u32)>,
    /// Out-of-band lexical scope chains for `SymbolicDeref` sites (indexed by the
    /// op's `scopes_idx`). `$::($name)::x` can only be recognised as an `OUTER::`
    /// lookup once the name string exists, by which time the compile-time scope
    /// shape it must be answered against is gone — so the emit point bakes it here.
    /// See [`crate::lex_scope::LexScopeChain`].
    pub lex_scopes: Vec<Arc<crate::lex_scope::LexScopeChain>>,
    /// Pre-compiled closure bodies embedded in this code chunk.
    pub closure_compiled_codes: Vec<Arc<CompiledCode>>,
    /// Compiled functions this closure/block body directly declares as nested
    /// `sub`s, keyed exactly as they were installed into the enclosing compile
    /// pass's functions table (post name-collision remap). `None` when the
    /// body declares no nested sub. Mirrors
    /// [`CompiledFunction::compiled_fns`] for the same reason: a `SubData`
    /// built from this code and invoked as a detached `Sub` VALUE from a
    /// foreign `CompiledFns` context cannot resolve a nested `RegisterSub`'s
    /// `compiled_routine_keys` from the caller's table alone (ADR-0019
    /// C6e-3c; see
    /// `todo/deep/c6e-legacy-body-drop-blocked-by-gate-rejected-shapes.md`).
    pub compiled_fns: Option<Arc<CompiledFns>>,
    /// Own local slots that reach an atomic-op builtin (`⚛$x`, `$x ⚛= v`,
    /// `cas($x, …)`) as the target VARIABLE. These builtins are compiled to a
    /// `__mutsu_*_var(name_str, …)` call and resolve the target by NAME from env
    /// (`atomic_current_value` falls back to `env.get(name)` for a non-`atomicint`
    /// scalar). Under the (B) per-store env-write a plain `my Int $x = 1` skips
    /// its env mirror, so the builtin would read the decl-seed placeholder.
    /// Consumed by the `compute_needs_env_sync` fold, which marks these slots
    /// env-synced so their mirror stays live for the by-name builtin.
    pub atomic_env_sync_locals: Vec<u32>,
    /// Every variable NAME that reaches an atomic-op builtin as the target,
    /// whether or not this code declares it — the free-variable analysis's view
    /// of `atomic_env_sync_locals`.
    ///
    /// `⚛$x` / `$x⚛++` / `cas($x, …)` compile to a `__mutsu_*_var("x", …)`
    /// CALL, so the op scan in `compute_free_vars` sees no name-write op and the
    /// target never counted as mutated. A closure that only ever bumps a
    /// captured `atomicint` therefore looked read-only, so `box_captured_lexicals`
    /// gave it no shared cell and the counter fell back to the name-keyed atomic
    /// lane — where an unrelated same-named lexical resets it. Folding these
    /// names into `free_var_writes` / `self_mutated` is what earns the binding a
    /// cell. Pin: `t/atomic-scalar-follows-its-binding.t`.
    pub atomic_target_syms: rustc_hash::FxHashSet<Symbol>,
    /// Every variable NAME that reaches an rw-arg-sink builtin (`cas` and
    /// siblings) as its target, at ANY nesting depth — a dedicated side
    /// channel into `needs_env_sync`, kept separate from `free`/`free_writes`
    /// on purpose.
    ///
    /// `cas $x, -> $v { ... }` passes `$x`'s name to the callee as a string
    /// constant, so the op scan never sees a read OR a write of `$x` — it is
    /// invisible to `free_var_syms`/`atomic_target_syms` alike. If a nested
    /// `start`/closure body RMWs a captured scalar this way, the outer
    /// frame's own per-store write to that scalar (after the closure was
    /// spawned) can wrongly skip its env/cross-thread-name-lane mirror,
    /// because nothing marked the slot `needs_env_sync`. Folding the name
    /// into `free` instead (as `atomic_target_syms` does for the write-path)
    /// would also change `block_captured_scalars`'s capture/cell-promotion
    /// classification for it — `cas` is deliberately kept off the
    /// cell-promoting lane (commit 85a43994e) and relies on its own
    /// name-keyed cross-thread reconciliation, so this field only affects
    /// `needs_env_sync`, never capture/ownership decisions. Bubbled
    /// transitively through nested closures in `compute_free_vars` up to
    /// (not past) the owning frame. Pin: `t/start-block-inline-arg-locals-clobber.t`.
    pub rw_arg_env_sync_syms: rustc_hash::FxHashSet<Symbol>,
    /// Out-of-band named-argument specs for `CallFuncNamed` sites (indexed by
    /// the op's `spec_idx`): which of the call's stack values are named-arg
    /// VALUES and under which keys. Lets a literal `:key(val)` call site skip
    /// the per-call Pair boxing.
    pub named_arg_specs: Vec<Arc<NamedArgsSpec>>,
    /// Parallel to `closure_compiled_codes`: `closure_escapes[i]` is true if the
    /// i-th child closure was created in an *escaping position* — its value is
    /// stored/returned/bound (assignment or `:=` RHS, `return`/`fail` operand,
    /// block tail, or a literal element) rather than immediately invoked (a call
    /// argument like `lives-ok {...}` / `map {...}`, or a control-construct
    /// block). Consumed by `compute_free_vars` to decide which captured-and-
    /// mutated own-locals need a shared `ContainerRef` cell (escape analysis,
    /// replacing the old `>=2 sibling closures` proxy).
    pub closure_escapes: Vec<bool>,
    /// Whether this compiled code represents a Routine (sub/method) as opposed
    /// to a Block (bare block / pointy block).  `return` signals are caught
    /// only at routine boundaries, allowing pointy-block returns to propagate
    /// up to the enclosing routine.
    pub is_routine: bool,
    /// Whether a Routine lexically encloses this code's definition site (the
    /// code itself counts when it is one) — the `Compiler::lexically_in_routine`
    /// its body was compiled under. With [`Self::is_routine`] it records the
    /// block's definition-site classification for compilers that inline its
    /// body, such as the map/grep callback compiler (ADR-0050).
    pub lexically_in_routine: bool,
    /// Whether `use fatal` was lexically active where this METHOD body was
    /// declared (`Compiler::fatal_pragma_active`, set by
    /// `compile_method_body`). A method's `CompiledFunction` is not kept past
    /// registration, only its `code`, so this carries the
    /// `CompiledFunction::captured_fatal_mode` value to method dispatch,
    /// which resets `Interpreter::lexical_fatal_mode` from it at entry
    /// (#11391). False for every other chunk.
    pub method_fatal_pragma: bool,
    /// ADR-21102 §2.1 for a METHOD body: whether its `--> T` spec can name
    /// nothing an activation binds (`Compiler::return_spec_capture_free`).
    /// A method keeps only its `code` past registration, so the flag and the
    /// per-routine cache it gates ([`Self::return_spec_cache`]) live here
    /// rather than on its `CompiledFunction`. False for every other chunk.
    pub return_spec_capture_free: bool,
    /// The registered name of the class or role a routine's `--> T` names in
    /// the scope that declares the routine, when the compiler saw its
    /// declaration: as `ParamCode::written_type`, for the return type
    /// (#23111). `None` for every other chunk.
    pub return_written_type: Option<String>,
    /// ADR-21102 §2.2-§2.3 for a METHOD body whose
    /// [`Self::return_spec_capture_free`] is set: its resolved return spec
    /// and the instance memo's type key, for one owner and registry
    /// generation. Not serialized; a decoded or cloned chunk starts cold.
    pub return_spec_cache: ReturnSpecCache,
    /// ADR-21102 extended to a METHOD body's parameters: whether every typed
    /// parameter's constraint can name nothing an activation binds, so its
    /// resolution and memo key are read once per generation and owner
    /// ([`Self::param_type_cache`]). False for every other chunk.
    pub param_types_capture_free: bool,
    /// The cache [`Self::param_types_capture_free`] gates. Not serialized.
    pub param_type_cache: ParamTypeCache,
    /// Whether this closure body was compiled in a fatal scope (inside a
    /// `try` block or under `use fatal`), so its call results pass
    /// [`OpCode::FatalizeCallResult`] (#18624). A carrier that recompiles the
    /// body (the inline map/grep loop) compiles it the same way.
    pub fatalize_calls: bool,
    /// Whether this chunk is compiled under `use v6.c`, where `$_` is
    /// dynamic, so it may read or assign a caller's `$_` through `CALLER::`;
    /// from 6.d on such an access is `X::Caller::NotDynamic` (#18988).
    /// Stamped by the compiler; false for a chunk built outside a compile.
    pub caller_topic_dynamic: bool,
    /// Whether a `CX::Succeed` raised inside this code (an explicit `succeed`,
    /// directly or from a routine it calls) unwinds PAST its call boundary.
    ///
    /// Raku installs a succeed handler only on a block that lexically contains
    /// a `when`/`default`; a routine or block without one lets the signal
    /// propagate dynamically to the caller's enclosing `given`/`when`, exactly
    /// as `last`/`next` reach a caller's loop. The routine and closure body
    /// compilers set this to `!body_scans::reaches_when(body)`; it stays
    /// `false` (absorb at the boundary) for every other chunk.
    pub succeed_passes_through: bool,
    /// Whether the body references the topic `$_` (its constant pool contains
    /// the name `"_"`, emitted by any read/write of `$_`). A routine gets a
    /// fresh `$_` (Any), so a positional-light call must shadow the caller's
    /// topic with Any before running such a body — but only when it is actually
    /// read, so a topic-free hot loop (`fib`) skips the shadowing write and
    /// keeps the frame-reuse fast path. Computed once in `compute_needs_env_sync`.
    pub reads_topic: bool,
    /// Whether the body's constant pool contains the bareword spelling of a
    /// native scalar type (`"int"`/`"str"`/`"num"`) -- the same sound,
    /// never-miss over-approximation `reads_topic` uses: a `~~ int`/`.^name`
    /// probe against a native-typed local compiles the type name in as a
    /// `GetBareWord` constant, so a body with none of the three strings in
    /// its pool cannot possibly introspect a native parameter's declared
    /// type. This gates the `__mutsu_type::` env-metadata write the
    /// light-call fast paths perform for a `NativeInt`/`NativeStr`/
    /// `NativeNum` parameter (#8686 Phase 0): that write forces a full env
    /// deep-copy on every call (measured: 100_000 calls of `sub f(int $x,
    /// int $y) { $x + $y }` went from 0 to 100_000 `env_deep_copies` under
    /// `MUTSU_VM_STATS=1` when the write was unconditional), which would
    /// have eaten most of the point of admitting native params onto the fast
    /// path at all. A body that never mentions `int`/`str`/`num` (the
    /// overwhelming majority of native-typed hot loops, including
    /// `JSON::Fast`'s own helpers) skips the write entirely; a stray,
    /// unrelated string constant spelled `"int"`/`"str"`/`"num"` only costs
    /// a harmless extra metadata write, exactly as a stray `"_"` costs
    /// `reads_topic` one shadow write. Computed once in
    /// `compute_needs_env_sync`.
    pub mentions_native_scalar_type_name: bool,
    /// Whether the body touches a routine-owned implicit (`$/`, `$0`,
    /// `$<name>`, `$!`): it sets one ([`Self::sets_routine_state`]), or its
    /// constant pool names one of those variables or `make` -- the sound
    /// over-approximation `reads_topic` uses. A routine that does gets a frame
    /// root of its own, which owns its `$/` and `$!` (ADR-12529 phase 3,
    /// `env::routine_owned`); a block that does shares its creating scope's
    /// through cells. Computed once in `compute_needs_env_sync`.
    pub uses_routine_state: bool,
    /// Whether the body itself runs an op that sets `$/` or `$!`: a regex
    /// smartmatch, `s///`, `S///`, a `.match` / `.subst` / `.subst-mutate` /
    /// `.parse` / `.subparse` / `.parsefile` call, or a `try` / `CATCH`.
    /// Computed once in `compute_needs_env_sync`.
    pub sets_routine_state: bool,
    /// Source line number (1-based) where this closure/block was defined.
    pub source_line: Option<i64>,
    /// Whether this compiled code represents a pointy block (`-> { }` / `<-> { }`).
    /// Pointy blocks are NOT routine boundaries — `return` propagates through
    /// them to the enclosing routine, and `&?ROUTINE` sees the enclosing routine.
    pub is_pointy_block: bool,
    /// Whether this compiled code is a WhateverCode body (`* + 1`, `* + *`),
    /// built by Whatever-currying. Like a pointy block it is no routine
    /// boundary, but its call frame is named after the code object rather than
    /// the pointy-block marker. Read by the light closure call (#13286).
    pub is_whatever_code: bool,
    /// The source a WhateverCode was written as (`*.not`), when the parser
    /// recorded it; rakudo's `.raku` / `.gist` of the closure print it.
    pub whatever_source: Option<std::sync::Arc<str>>,
    /// `sub (...) is hidden-from-backtrace { }`: the closure's call frame is
    /// no line of a backtrace.
    pub is_hidden_from_backtrace: bool,
    /// Whether this is a single-`$`-sigiled-parameter pointy block (`-> $v {
    /// }`, compiled via `Expr::Lambda`) whose one parameter must be marked
    /// readonly (`ReadonlyKind::Alias`) at the call site. Set only for the
    /// plain, trait-less, non-sigilless, non-WhateverCode shape — a traited
    /// (`is rw`/`is copy`) or multi-param pointy block instead carries a real
    /// `ParamDef` and is marked by the ordinary signature-binding path
    /// (`binding_signature.rs`). Consumed by `call_compiled_closure_with_topic`,
    /// NOT by an injected body prologue statement — see the comment on
    /// `Compiler::compile_expr_lambda`'s `pointy_alias_param` for why a
    /// prologue statement is unsafe here (it also runs inside several
    /// `push_call_frame`-bypassing "fast native loop" paths, which would leak
    /// the mark permanently).
    pub pointy_alias_param: bool,
    /// Whether this block was written directly as the callback of a
    /// `.map`/`.grep` (method or listop form) whose SOURCE provably yields bare
    /// items — a list of literals, a `Range`, `%h.keys` (the same
    /// `crate::compiler::Compiler::for_iterable_yields_bare_items` oracle the
    /// `for`-loop topic marking uses). raku binds the callback's implicit `$_`
    /// to the source element, so with no container behind that element
    /// `$_ = ...` is `X::AdHoc` "Cannot assign to an immutable value"
    /// (`(1, 2).map({ $_ = 5 })`) — while `@a.map({ $_ = 5 })` writes through.
    ///
    /// Decided at COMPILE time from the receiver's syntax rather than at
    /// runtime from the element's shape: a real `Array`'s elements are stored
    /// bare in mutsu, so a runtime "is this item a container" test would
    /// additionally reject `@a.list.map({ $_ = 5 })`, `@a[0..1].map(...)` and
    /// `@a.Seq.map(...)`, all of which raku accepts (measured 2026-09-05).
    ///
    /// Consumed at the loop/call site (`resolution_map_grep*.rs`,
    /// `call_compiled_closure_with_topic`), never as a body prologue — see
    /// `pointy_alias_param` above for why a prologue leaks the mark.
    pub immutable_topic: bool,
    /// This block was written directly as the callback of a `.map`/`.grep`/
    /// `.first` call, so [`CompiledCode::immutable_topic`] is that call site's
    /// own verdict (`@a[0..1].map({ $_ = 5 })` writes through even though its
    /// receiver is a `List`). A callback that arrives as a value has no such
    /// verdict, and the runtime decides from the receiver's List-vs-Array
    /// identity instead (`MapGrepPlanSlot::immutable_source`).
    pub topic_site_decided: bool,
    /// The declarator documentation (`#|`/`#=`) of the anonymous sub or
    /// block this chunk is the body of; `.WHY` on the closure reads it
    /// (ADR-0136).
    pub declarator_doc: Option<std::sync::Arc<crate::decl_doc::DeclDoc>>,
    /// This body writes the implicit topic BY NAME (`$_ = ...`, `$_++`, ...).
    ///
    /// Read by `call_compiled_closure_with_topic`, which only aliases a bare
    /// block's `$_` to the caller's container when the block can actually
    /// write it. Aliasing installs a cell in the caller's env under the
    /// argument's source name and registers an exit writeback, so doing it for
    /// every block call is both wasted work and observable: `Log::Timeline`'s
    /// nested `Task.log: { ... }` blocks never touch `$_`, and the writeback
    /// re-published an outer task's state over the inner one's (its
    /// `logging.rakutest` reported the OUTER task's id for the inner task's
    /// end entry).
    pub writes_topic: bool,
    /// This chunk is a routine declared INSIDE another routine's body (`my sub`
    /// or `sub` within `sub mk { ... }`), so the free variables it writes are
    /// that routine's own lexicals and their readonly state is whatever the
    /// routine's frame says when a code object for it is made (see
    /// `Interpreter::capture_readonly_state`). A top-level routine's free
    /// variables belong to no running frame. Set by the sub-body compile.
    pub declared_in_routine: bool,
    /// A named routine body declared outside every routine and closure body:
    /// its lexical outer is the program scope, so its frame's by-name lookups
    /// of lexicals skip the caller frames (ADR-12529 phase 3,
    /// `env::static_link`). Set by the sub-body compile.
    pub outer_is_unit: bool,
    /// The compilation unit's own mainline (the program's, an `EVAL`'d unit's
    /// or a module's): a BEGIN-time capture of one of its scalars is a cell
    /// the scalar's declaration adopts when the mainline runs (ADR-19885).
    /// Set by `Compiler::compile` for an `is_mainline` compile.
    pub unit_mainline: bool,
    /// ADR-20111: per `CallFunc` site marked
    /// `StaticArgTypes::with_owed_arg_consumer`, the bit mask of its
    /// positional arguments that are results of owed-argument call sites,
    /// sorted by the site's op index.
    pub owed_arg_masks: Vec<(u32, u32)>,
    /// The ops that store a modified element back, sorted (see
    /// `opcode/compound_store_sites.rs`).
    pub compound_store_sites: Vec<u32>,
    /// Per positional subscript op whose target may be a value no container
    /// holds, what the target is, sorted by op index (see
    /// `opcode/subscript_target_sites.rs`).
    pub subscript_target_sites: Vec<(u32, u32)>,
    /// A named routine declared inside a mainline block (a bare block, a loop
    /// body, a closure body): its names resolve through that block's
    /// activation, not only the program scope, so a value call must keep the
    /// code object's captured env (#18083). Set by the sub-body compile.
    pub declared_in_block: bool,
    /// On a routine declared at a compunit's top level whose body names
    /// lexicals by string (`static_name_lookup`): the plain user lexicals
    /// (env keys) declared only in the unit's nested blocks. The program scope
    /// may bind them while a block calls the routine, but they are not in its
    /// lexical outer, so its frame hides them (`Env::set_unit_hidden`,
    /// #13604). `None` for any other code. Set when the unit's compile
    /// finishes.
    pub unit_hidden_lexicals: Option<Arc<rustc_hash::FxHashSet<Symbol>>>,
    /// Whether this code READS the legacy argument array `@_`.
    ///
    /// This is the one thing that lets a routine accept more positional
    /// arguments than its signature names: rakudo refuses a surplus for
    /// `sub f { $^x }` but allows it for `sub f { $^x; @_.elems }`, where the
    /// leftovers flow into `@_`. Measured against rakudo 2026.07 (#7619); note
    /// a `%_` read does NOT buy the same leniency, because `%_` is about
    /// *named* arguments and has no bearing on positional arity.
    ///
    /// It lives here rather than being derived from the body at bind time
    /// because a compiled closure's `SubData::body` is EMPTY — the AST is gone
    /// once `cc` exists — so the binder cannot re-derive it. This is the
    /// "dedicated field threaded from the AST through to the runtime `Sub`"
    /// that `news/2026-08/template-mojo-triage-closed.md` said the fix needed;
    /// the alternative it rejected (reserving a synthetic `params` entry) leaks
    /// into every site that reads a Sub's raw `params`.
    pub reads_args_array: bool,
    /// Whether this code reads the implicit named-argument hash `%_`.
    /// Placeholder signatures accept leftover named arguments only in that case.
    pub reads_args_hash: bool,
    /// Whether this code contains opcodes that write to env (SetGlobal,
    /// AssignExpr, PostIncrement, etc.). Used by call_compiled_method to
    /// skip the expensive env merge when the method body is read-only.
    pub has_env_writes: bool,
    /// Whether this code reads/writes outer-scope variables via GetGlobal
    /// that are NOT method-local (attributes, params, special vars).
    /// When true, the fast method path cannot use a fresh env.
    pub may_capture_outer_vars: bool,
    /// Bitmap: true if `local[i]` needs to be synced to env (because it's
    /// referenced by GetGlobal/SetGlobal in this code or closures exist).
    /// Locals that are only accessed via GetLocal don't need env sync,
    /// reducing env size and clone cost.
    pub needs_env_sync: Vec<bool>,
    /// Bitmap: true if `local[i]` is an anonymous `state` variable whose
    /// `__mutsu_state_key::` metadata entry has no reader, so `StateVarInit`
    /// skips publishing it. See `opcode/state_slot_flags.rs`.
    pub state_meta_unread: Vec<bool>,
    /// Bitmap: true if `local[i]` is an anonymous `state` variable nothing
    /// reads by name, so `StateVarInit` does not mirror it into the env. See
    /// `opcode/state_slot_flags.rs`.
    pub state_env_free: Vec<bool>,
    /// Per-consumer lexical-slot synchronization sets (ADR-0018). Their union
    /// contributes to `needs_env_sync` without widening unrelated slots.
    pub env_consumer_slots: EnvConsumerSlots,
    /// Bitmap: true if `local[i]`'s NAME occupies more than one `locals` slot —
    /// a genuine inner-block shadow under the `MUTSU_SHADOW_SLOTS` gate (§1.4).
    /// The name-keyed env can hold only ONE value per name, so the whole-locals
    /// env broadcast (`sync_env_from_locals` and the regex-interpolation sync)
    /// must skip these slots: pushing an arbitrary (last-iterated) same-named
    /// slot clobbers the live value with an uninitialized/stale sibling's. The
    /// per-write mirror (`flush_local_to_env`) keeps env tracking the live
    /// slot's writes instead. With the gate off `alloc_local` get-or-creates by
    /// name, so names are unique and this is all-false (byte-identical).
    pub dup_named_locals: Vec<bool>,
    /// Whether any entry of [`dup_named_locals`](Self::dup_named_locals) is
    /// set, recorded where that table is built so a closure creation can ask
    /// in O(1) instead of scanning every local of the frame (#9170).
    pub has_dup_named_locals: bool,
    /// Slots that MORE THAN ONE declaring scope of this compiled unit `my`-declares.
    ///
    /// The shadow-slot allocator mints a fresh slot only for a *genuine* shadow
    /// — a name already declared by an ACTIVE ANCESTOR scope. Two SIBLING
    /// blocks that each declare `my $a` deliberately share one slot
    /// (`declare_local`'s "a name left in the monotonic `local_map` by an
    /// already-popped sibling block" case), because nothing observes both at
    /// once through the slot. Something does now: ADR-0024's block-scope
    /// capture boxes the declaring scope's slot into a shared cell, and boxing
    /// a slot two sibling scopes take turns owning fuses their two independent
    /// bindings into one. Such a slot is recorded here at declaration time so
    /// that capture can decline to box what the slot holds
    /// (`roast/S02-names-vars/variables-and-packages.t`, three sibling blocks
    /// each declaring `my $a` plus a sub over it) -- except a binding known to
    /// be the capturing scope's own: the hoisted pass's seed, or a slot that
    /// scope's `my` already filled (`CompiledSubDeclPlan::own_scope_decl_slots`).
    pub multi_scope_slots: std::collections::HashSet<u32>,
    /// `(slot, shadowed)` for every slot of a declaration that shadows a
    /// variable of an enclosing scope of this chunk: `shadowed` is the slot the
    /// name denotes around that scope. In ascending order of `slot`.
    pub shadowed_slots: Vec<(u32, u32)>,
    /// Per statement-position `OpCode::BlockScope` (keyed by the op's index):
    /// the slots of every name the block shadows that belong to a STILL-LIVE
    /// enclosing binding other than the one the name denotes once the block
    /// exits. Block exit restores a block-declared name's formerly visible
    /// slot from the name-keyed `restored_env`; that one value is right only for
    /// the immediately enclosing binding, so these further-out slots must be
    /// left untouched (`my $x = 1; { my $x = 2; { my $x = 3 }; say $OUTER::x }`
    /// must keep the outermost slot at `1`, #10856). Recorded only under shadow
    /// slots, and only for blocks that shadow a name declared two or more
    /// scopes out. The slots of the chunk's `our` variables whose name means a
    /// `my` after the block are listed too: the exit does not refresh that name
    /// from the package variable (#23622).
    pub block_scope_protected_slots: rustc_hash::FxHashMap<u32, Box<[(Symbol, u32)]>>,
    /// Names `my`-declared (or `constant`-declared) in THIS code's body — the
    /// block's own fresh lexical bindings. The closure-exit caller-writeback
    /// scan must not propagate them to a same-named caller lexical: with the
    /// flattened env a `.map({ my $spec = ... })` inside a method otherwise
    /// clobbers the calling method's `$spec` parameter on block exit (how
    /// zef's `provides-spec-matcher` corrupted `contains-spec` and dropped
    /// JSON::OptIn from the prereq list). A declared name that is ALSO a free
    /// var (used before its declaration, so it refers to the outer binding)
    /// keeps the writeback.
    pub my_declared_sym: rustc_hash::FxHashSet<Symbol>,
    /// Dynamic variables `my`-REdeclared in THIS code's body (`my $*x = ...`,
    /// env-keyed `*x`). Kept separate from `my_declared_sym`, whose consumers
    /// (e.g. ADR-0024 free-var slot binding in `vm_register_sub_ops.rs`)
    /// document that it holds only plain `my` lexicals. A fresh `my $*x`
    /// redeclaration is scoped to its block/closure invocation exactly like a
    /// plain `my`, so the map/grep inline-loop save/restore
    /// (`push_block_declared_keys`) and the closure-exit caller-writeback scan
    /// must treat it as body-private — while a plain `$*x = ...` write-through
    /// to an existing outer dynamic (never in this set) propagates out.
    /// Unlike `my_declared_sym` there is no "also a free var" exemption:
    /// every dynamic READ compiles to a by-name `GetGlobal` (no local slot),
    /// so a declared-and-read dynamic always looks like a free var, and the
    /// exemption would swallow the set whole.
    pub dynamic_declared_sym: rustc_hash::FxHashSet<Symbol>,
    /// The subset of [`Self::dynamic_declared_sym`] declared in this chunk's own
    /// top scope (not inside a nested block): only a read before such a
    /// declaration is the `X::Dynamic::Postdeclaration` case; a read before a
    /// block-nested `my $*x` is an ordinary not-found `Failure` (#17113).
    pub dynamic_toplevel_declared_sym: rustc_hash::FxHashSet<Symbol>,
    /// The subset of `my_declared_sym` bound by a `my enum` — its type name and
    /// every variant name. Unlike a `my` variable these get no local slot, so
    /// every bareword read of one looks like a free variable to
    /// `compute_free_vars`; that free-var status would then exempt them from the
    /// very writeback filter `my_declared_sym` exists for. They are subtracted
    /// from `free_var_syms` instead, which is also what keeps them resolving to
    /// the block's own binding inside a `whenever` callback.
    pub my_declared_enum_sym: rustc_hash::FxHashSet<Symbol>,
    /// The `my enum` type and variant names an ENCLOSING compilation declared
    /// before this closure, method or sub was written (the enclosing code's
    /// `my_declared_enum_sym` plus what it inherited). With
    /// `my_declared_enum_sym` it says which bare names this code lexically
    /// sees as enum keys, so such a name answers the enum value ahead of a
    /// same-spelled nested package type (`exec_get_bare_word_op`).
    pub enclosing_enum_key_syms: rustc_hash::FxHashSet<Symbol>,
    /// Names bound by a single, plain-scalar `for`-loop parameter (`for @a ->
    /// $i {...}`) declared anywhere in this compiled code. Like
    /// `my_declared_enum_sym`, these get no local slot when the name has none
    /// already (the loop's per-iteration binding writes env-only inside the
    /// `ForLoop` opcode exec, not a compiled name-write op), so a pure body
    /// read of the param looks like a free variable to `compute_free_vars`
    /// and would otherwise be rewritten to `GetUpvalue` -- resolving against
    /// whatever same-named OUTER lexical this code happened to capture,
    /// bypassing the loop's own binding entirely. Subtracted from
    /// `free_var_syms` instead. See
    /// `todo/tickets/closure-for-loop-param-hijacked-by-same-named-captured-outer.md`.
    pub for_loop_param_syms: rustc_hash::FxHashSet<Symbol>,
    /// Names this code declares in EXPRESSION position (`(my $p := ...)`,
    /// `(my $x = 1)`, compiled as `Expr::DoStmt(VarDecl)`).
    ///
    /// Such a declaration is env-only — it gets no local slot — so its store op
    /// looks exactly like a write to an enclosing same-named lexical. That is
    /// wrong on the axis that matters here: the name is this code's OWN binding,
    /// so it must not make an enclosing scope's same-named local "captured and
    /// mutated" and earn it a shared `ContainerRef` cell. It did — an unrelated
    /// later `my Pair $p` in the enclosing scope then found the cell instead of
    /// its own fresh binding (roast S02-types/pair.t #181). The enclosing scope's
    /// `captured_mutated` / `needs_cell` loop skips these names.
    ///
    /// ONLY that axis is corrected. The name stays a free variable and the store
    /// still writes through to the enclosing binding, which is both the
    /// pre-existing scope leak (`raku` keeps the outer binding, mutsu overwrites
    /// it — see `todo/tickets/expression-position-my-has-no-scope.md`) and what
    /// roast S02-types/whatever.t #45 asserts, so it must not be "fixed" here.
    pub expr_declared_syms: rustc_hash::FxHashSet<Symbol>,
    /// Free variables this code (and its nested closures) reference from an
    /// enclosing scope: names used via GetGlobal-family ops that are not this
    /// code's own locals. For a closure body this is the set of captured
    /// lexicals whose per-instance mutable state actually matters, so the
    /// closure-call path can persist/restore only these instead of iterating
    /// the entire (~100-entry) captured env. Empty until `compute_free_vars`
    /// runs (during `compute_needs_env_sync`).
    pub free_var_syms: Vec<Symbol>,
    /// The lexical import chains of this code's [`OpCode::LexImportCall`]
    /// sites: per site, the ids of the import sets of the `use`-blocks
    /// lexically enclosing it, innermost first (ADR-8751 stage 1).
    pub lexical_import_chains: Vec<Vec<Symbol>>,
    /// The import sets lexically around this closure body where it was
    /// attached to its creating code, innermost first: a recompile of the
    /// body from its AST starts inside them even when no call site of the
    /// body recorded a chain (a `supply` body whose nested `whenever`
    /// closure calls the imported routine).
    pub enclosing_import_chain: Vec<Symbol>,
    /// The import regions (`OpCode::ImportScope::region`) of the blocks this
    /// code was written in, innermost first: a frame of this code does not
    /// hide what those blocks imported (`hide_unit_names_from_frame`).
    pub enclosing_import_regions: Vec<Symbol>,
    /// The routines declared in the scopes around this closure body where it
    /// was attached to its creating code, in declaration order, and for each
    /// import set around it how many of them were declared when the set was
    /// opened: a recompile of the body (a map/grep loop body) keeps a routine
    /// declared after a set's `use` (a block's own `multi infix:<+>`) winning
    /// over that set's imports of the name, as the original compile did.
    pub enclosing_routine_decls: Vec<Symbol>,
    /// See [`Self::enclosing_routine_decls`].
    pub enclosing_set_decl_marks: Vec<(Symbol, u32)>,
    /// The lexical import chains of this code's `EVAL` calls (one per distinct
    /// chain, innermost first): the sets an EVAL'd unit starts inside
    /// (`Interpreter::eval_lexical_import_chain`). Empty when the code calls
    /// no `EVAL` by name.
    pub eval_site_chains: Vec<Vec<Symbol>>,
    /// §1.3 closure-capture slot bake: parallel to `free_var_syms`, the CREATING
    /// frame's compile-time local slot for each free variable (`local_map` at the
    /// closure's emit point, baked by `Compiler::add_closure_code_baked`), or
    /// `None` when the name is not a local there (an ancestor lexical / global).
    /// Under `MUTSU_SHADOW_SLOTS` a name can occupy several creator slots, so the
    /// runtime capture paths (`capture_closure_env`, `capture_upvalues`,
    /// `box_captured_lexicals`) must resolve the emit-point slot, not an
    /// `rposition` name search (which always picks the innermost shadow, wrong
    /// for a closure created outside that shadow's block). Read only when shadow
    /// slots are active; empty for hand-built chunks (falls back to the name
    /// search).
    pub free_var_parent_slots: Vec<Option<u32>>,
    /// Parallel to `upvalue_syms`: the creating frame's compile-time local slot
    /// for each upvalue, baked exactly like `free_var_parent_slots` (see there).
    pub upvalue_parent_slots: Vec<Option<u32>>,
    /// Bare names this code reads through an `$OUTER::` reference (`$OUTER::x` →
    /// `x`). Populated by `compute_free_vars` from `GetOuterVar` ops. The closure
    /// snapshots each such name's captured enclosing value under a reserved
    /// `__mutsu_outer::<name>` env key so `get_outer_var` can resolve it even after
    /// the running frame overwrites the plain name (e.g. a fresh topic `$_`).
    pub outer_ref_names: Vec<String>,
    /// Free variables (names not in this code's own locals) that this code or a
    /// nested closure *writes* (assign / inc-dec / bind). Folded up from nested
    /// closures so an enclosing scope can tell which of *its* locals are mutated
    /// from inside a closure. Used to compute `captured_mutated_locals`.
    pub free_var_writes: Vec<Symbol>,
    /// Sigilless parameter names that also name an enclosing scalar lexical.
    /// Raku keeps the two source namespaces separate, but both spellings use
    /// the same runtime key after sigil stripping. The nested compiler records
    /// these names so `compute_free_vars` can retain the enclosing scalar even
    /// though the sigilless parameter is present in `locals`.
    pub forced_free_var_syms: Vec<Symbol>,
    /// Subset of [`Self::forced_free_var_syms`] written by this body. These
    /// names must participate in closure writeback and cell analysis just like
    /// an ordinary free-variable assignment.
    pub forced_free_var_writes: Vec<Symbol>,
    /// `(name, start, end)`: the ops `start..end` are those of a nested block
    /// that declares `name`, which an enclosing frame declares too. Taken by
    /// [`Self::force_shadowed_outer_captures`]: empty once the chunk is final.
    pub block_shadow_ranges: Vec<(Symbol, u32, u32)>,
    /// Free `@`/`%` container variables this code mutates IN PLACE (via a mutating
    /// method like `push`/`append`, or an element/index assignment) without ever
    /// rebinding the whole container by name. Such mutations are NOT `SetGlobal`
    /// name-writes, so they never appear in `free_var_writes`; this set captures
    /// them separately so a nested named sub that mutates a captured outer
    /// container (e.g. a user `trait_mod:<is>` pushing to an outer `@names`) can
    /// have that container boxed into a shared `ContainerRef` cell at its
    /// declaration site (see `needs_cell_named_sub` / box_decl_local_cell and
    /// docs/captured-outer-cell-sharing.md §7.2). Kept SEPARATE from
    /// `free_var_writes` so it never perturbs the default-build precise-writeback
    /// drain (which keys on `free_var_writes`); it only feeds the gated cell
    /// boxing.
    pub free_var_container_writes: Vec<Symbol>,
    /// Free plain-scalar names (`$`-sigil, a user lexical) that reach a call as a
    /// positional argument anywhere in this code or a closure nested at any
    /// depth. The call's parameter may be `is rw` / `is raw`, and then the
    /// callee writes straight into the caller's variable: a write that no
    /// name-write op shows, so `free_var_writes` never lists it.
    ///
    /// The creating frame reads this to treat such a capture, in a closure that
    /// escapes, as a captured-and-mutated one (`compute_free_vars`): without a
    /// shared cell the closure's `is rw` binding mints a cell of its own over a
    /// by-value snapshot, which a spawned thread cannot publish back
    /// (`start { bump($n) }` with `sub bump($p is rw)` lost every update, #12042).
    /// Kept SEPARATE from `free_var_writes` for the reason
    /// `rw_arg_env_sync_syms` is: the writeback gates key on that set, and a
    /// call argument is only a *possible* write.
    pub free_var_call_arg_syms: Vec<Symbol>,
    /// Cell requirements of directly-nested *named subs* (declared in this
    /// scope), each a `(free_var_writes_and_call_args, needs_cell_named_sub_free)`
    /// pair copied from the sub's finalized `CompiledCode`. The first set also
    /// includes in-place container writes and free scalar call arguments, which
    /// may be written through an `is rw` / `is raw` parameter. A named sub is
    /// always reachable
    /// (callable any time after declaration) and — unlike a closure — has no
    /// runtime creation op (`RegisterSub` is hoisted to the top of the scope,
    /// before the captured local is even declared). So `compute_free_vars` uses
    /// these to compute `needs_cell_named_sub`, and the VM boxes those locals into
    /// a shared cell at their *declaration site* (see
    /// docs/captured-outer-cell-sharing.md), letting `via(); via()` accumulate
    /// through a shared cell instead of the `env_dirty` blanket reconcile. Kept
    /// SEPARATE from the closure-driven `needs_cell_locals`: closures are boxed
    /// precisely at their creation op (`box_captured_lexicals`, scoped to the exact
    /// captured slot), whereas named-sub boxing happens at the declaration site, so
    /// it must only fire for locals a named sub actually *writes* — never for an
    /// unrelated same-named local in a sibling block (which would wrongly box e.g.
    /// a `let`-restored variable; same-named `my` locals share one slot).
    pub named_sub_captures: Vec<(Vec<Symbol>, Vec<Symbol>)>,
    /// Frame-lexical routines (ADR-0113) this chunk calls by bare name. A
    /// `CallFunc`/`CallFuncNamed` whose callee is
    /// listed here dispatches straight to that routine, never through the
    /// name-keyed resolution: the routine is not in the registry at all.
    /// Empty for almost every chunk, so the call handlers' probe is one
    /// `is_empty` test.
    pub lexical_routines: Vec<FrameLexicalRef>,
    /// Frame-lexical routines a mainline block declares (ADR-20766): each
    /// `(name constant, routine)` pair is one block's binding of the name.
    /// Unlike [`Self::lexical_routines`], whose entry covers the whole chunk,
    /// this one covers only the call sites inside the declaring block: the
    /// compiler gave those sites a name constant of their own
    /// (`compiler::block_lexical_routines`), so a call of the same name
    /// elsewhere in the chunk keeps resolving by name.
    pub block_lexical_routines: Vec<(u32, FrameLexicalRef)>,
    /// Bare call names (`f(...)`) this chunk compiled as a call on the code
    /// variable `&f` because a `my &f` binding (or `&f` parameter) in scope
    /// shadows any routine of that name. A runtime path that compiles this
    /// chunk's AST again on a fresh compiler (the inline `map`/`grep` path, a
    /// sequence generator) has no scope chain, so it re-seeds these names to
    /// reach the same binding instead of the outer routine.
    pub amp_shadowed_calls: Vec<Symbol>,
    /// Bare call names (`h(...)`) this chunk compiled as a call of the routine
    /// although a `my &h` binding (or `&h` parameter) of an outer scope was
    /// visible, because a nearer scope declares `sub h` (#13855). The call's
    /// run-time resolution must not take that outer `&h` as a lexical override
    /// of the routine.
    pub routine_shadowed_calls: Vec<Symbol>,
    /// Block-declared routines (ADR-12529 phase 2) this closure chunk names by
    /// bare name: `g` for a `sub g` declared in an enclosing block, loop body
    /// or closure body, read from here as `g(...)` or `&g`. Such a call compiles
    /// as `&g(...)` (`CallOnCodeVar`), and `compute_upvalues` makes `&g` an
    /// upvalue, which the creating frame fills with the code object of the
    /// activation that declared `g` (`bind_lexsub_upvalues`). Empty for every
    /// other chunk.
    pub lexsub_refs: Vec<Symbol>,
    /// `(name_idx, upvalue index)` of each `GetCodeVar` that reads one of
    /// [`Self::lexsub_refs`]: the `&g` value is the captured binding, not the
    /// routine the name resolves to at the read.
    pub code_var_upvalue_reads: Vec<(u32, u32)>,
    /// `(read, index)` op positions of each `@var[subscript]` the compiler
    /// emitted as a single variable read followed by a positional `Index`
    /// (ADR-18637): the only pairs `fuse_upvalue_index_reads` may fuse once
    /// the read has become a `GetUpvalue`. A compile-time scratch list:
    /// consumed by `compute_upvalues` and never encoded.
    pub upvalue_index_candidates: Vec<(u32, u32)>,
    /// The [`Self::container_ref_capture_syms`] that only a
    /// `GetGlobalDeferred` read asked for: it needs the container just while
    /// the variable holds nothing, so the name may still be an upvalue. A
    /// compile-time scratch list: read by `compute_upvalues` and never encoded.
    pub deferred_root_syms: Vec<Symbol>,
    /// Slots of this code's own plain `$` locals that a `.VAR` here
    /// reflects. A compile-time scratch list: `compute_free_vars` boxes the
    /// ones a closure cell-ifies at their declaration instead (ADR-21433 D1),
    /// and it is never encoded.
    pub var_reflected_slots: Vec<u32>,
    /// True when this chunk or one of its nested closures has
    /// `lexical_routines`. A closure created from such a chunk registers its
    /// body with the interpreter, so a runtime recompile of that body (the
    /// carrier paths that compile a closure's AST instead of running its
    /// chunk) inherits the same call table (ADR-0113).
    pub lexical_subtree: bool,
    /// When a call of this routine body keeps the routines the body registers
    /// (`compiler::inner_routine_escape`, #20997).
    pub inner_routine_escape: InnerRoutineEscape,
    /// Full free-variable set (reads AND writes) of each directly-nested
    /// *registered routine*'s finalized `CompiledCode`
    /// (`CompiledFunction::code.free_var_syms`) — one entry per nested
    /// `sub`/`multi sub` declared in this scope (pushed by
    /// `Compiler::compile_sub_body_with_deprecation`) and one per method body
    /// of a `class`/`role`/`grammar` declared in this scope (pushed by
    /// `Compiler::compile_method_body`). Unlike `named_sub_captures` (writes
    /// only, drives cell-boxing), this feeds `compute_free_vars`'s ordinary
    /// `free` set the same way a nested anonymous closure's `free_var_syms`
    /// already does (see the `closure_compiled_codes` fold below).
    ///
    /// Both producers share one property that makes this channel necessary:
    /// the routine is installed into a registry (the sub table, or the type's
    /// method table) by a `RegisterDecl` op and has NO runtime
    /// closure-creation op, so it never lands in `closure_compiled_codes` and
    /// the enclosing scan cannot otherwise see which outer lexicals its body
    /// references. Without this fold, a variable referenced ONLY from inside
    /// such a body is silently missing from the closure env this code
    /// snapshots when treated as a Callable value
    /// (`MakeBlockClosure`/`MakeAnonSub`), and the body reads `Nil`/`Any` at
    /// call time — even though the ordinary "own local referenced by a nested
    /// routine" case (handled by `compute_needs_env_sync`'s
    /// `defines_lazy_body` env-sync gate) works fine. See
    /// `news/2026-08/nested-named-sub-free-var-capture.md` and
    /// `news/2026-08/class-method-in-block-free-var-capture.md`.
    pub nested_routine_free_reads: Vec<Vec<Symbol>>,
    /// Declaration plans (`decl_plans` indices — the `RegisterDecl` operand)
    /// of a named sub (#10960), a class (#10999) or a role (#11078) whose
    /// by-name reads are all folded into [`Self::lazy_body_env_sync_slots`],
    /// so their `RegisterDecl` does not force `compute_needs_env_sync`'s
    /// every-local fold (see `compiler/lazy_body_env_sync.rs`).
    pub bounded_lazy_decl_plans: Vec<u32>,
    /// This frame's local slots a bounded declaration reads by name.
    pub lazy_body_env_sync_slots: Vec<u32>,
    /// Every name a bounded class/role declaration of this code reads by
    /// name, whether or not it is one of this frame's locals: a declaration
    /// nested in a routine body can reach the ENCLOSING frame's lexicals, and
    /// unlike a nested sub its reads are not part of this code's
    /// `free_var_syms`, so the enclosing declaration's bound folds these in
    /// (#11116).
    pub lazy_decl_reads: Vec<Symbol>,
    /// The variables each lexically visible nested sub called (or fetched as
    /// `&name`) from this code WRITES, one entry per call site. Kept apart from
    /// `nested_routine_free_reads` (reads and writes together) and from
    /// `free_var_writes` (capture boxing); only the readonly-registry
    /// reconcile reads it, via `nested_sub_written_free`.
    pub nested_routine_free_writes: Vec<Vec<Symbol>>,
    /// `nested_routine_free_writes` minus this code's own locals: the free
    /// variables a by-name nested-sub call may write. See
    /// `Interpreter::capture_readonly_state` (#10400).
    pub nested_sub_written_free: Vec<Symbol>,
    /// Own locals that a directly-nested named sub WRITES (computed from
    /// `named_sub_captures`). The VM boxes these into a shared `ContainerRef` cell
    /// at their declaration site (`box_decl_local_cell`). Distinct from
    /// `needs_cell_locals` (closure-driven) — see `named_sub_captures`.
    pub needs_cell_named_sub: Vec<Symbol>,
    /// Exact owner slots whose containers are captured by `WrapVarRef` in ANY
    /// nested compiled code (a directly nested named sub, a pointy block, an
    /// anon `sub {}`, a bare block, a class/role method, `start`/`supply` —
    /// ADR-0032 D2). Kept slot-addressed so a same-named lexical in another
    /// block is not boxed at its declaration site. Named `_ref_capture_` (not
    /// `_named_sub_`) because this is populated by `Compiler::emit_wrap_var_ref`
    /// (D1) at every WrapVarRef emit site and bubbled to the owning frame by
    /// `Compiler::bubble_container_ref_capture_syms` (D2), not by a
    /// named-sub-specific peephole.
    pub needs_cell_ref_capture_slots: Vec<u32>,
    /// Free variables whose raw container is consumed by `WrapVarRef`. Runtime
    /// reference wrapping may read a captured env cell only for this explicit
    /// set; ordinary same-named env cells must not override a shadow value.
    /// Populated at emission time by `Compiler::emit_wrap_var_ref` (ADR-0032
    /// D1) whenever the name is not a local of the emitting frame, and
    /// bubbled transitively across nested-code boundaries by
    /// `Compiler::bubble_container_ref_capture_syms` until it reaches the
    /// frame that owns the name (see `needs_cell_ref_capture_slots`).
    pub container_ref_capture_syms: Vec<Symbol>,
    /// Named-sub writes of a NON-own (ancestor) lexical, bubbled up so the ancestor
    /// that declares the local folds it into its own `needs_cell_named_sub`
    /// (mirrors `needs_cell_free_vars` for closures).
    pub needs_cell_named_sub_free: Vec<Symbol>,
    /// Free-variable captures of directly-nested *`our`-scoped* named subs. Unlike
    /// a plain `my sub`, an `our sub` is installed into the package registry and
    /// stays callable *after* its declaring block exits, but a registry routine has
    /// no per-sub closure env. So the lexicals it READS (not just writes) must be
    /// boxed into a shared `ContainerRef` cell at their declaration site AND
    /// persisted into `Interpreter::escaped_our_lexical_cells`, so a call made after
    /// the block reads the live cell instead of `Nil`. Each entry is one our-sub's
    /// full free-var set (reads ∪ writes ∪ bubbled ancestor cell-needs). Computed
    /// into `needs_cell_escaping_our_sub` / `_free` by `compute_free_vars`.
    pub escaping_our_sub_captures: Vec<Vec<Symbol>>,
    /// Own locals captured (read or written) by a directly-nested `our`-scoped named
    /// sub. The VM boxes these at their declaration site and persists the cell so the
    /// escaped sub resolves them after the block exits. See `escaping_our_sub_captures`.
    pub needs_cell_escaping_our_sub: Vec<Symbol>,
    /// Escaping-our-sub captures of a NON-own (ancestor) lexical, bubbled up so the
    /// ancestor that declares the local folds it into its own
    /// `needs_cell_escaping_our_sub` (mirrors `needs_cell_named_sub_free`).
    pub needs_cell_escaping_our_sub_free: Vec<Symbol>,
    /// Slotless `for` parameters (`for ... -> $i`, bound by name in this
    /// frame's env, so never a declaration to box) captured by a nested
    /// `our` sub of a `GLOBAL` mainline block. `RegisterSub` boxes the env
    /// binding in place and persists it like a `needs_cell_escaping_our_sub`
    /// local (mutsu#10647).
    pub escaping_our_env_params: Vec<Symbol>,
    /// Own locals that are BOTH captured by a nested closure AND mutated after
    /// their declaration (reassigned/inc-dec in this scope, or written from
    /// inside a nested closure). Such a local must be a shared container so the
    /// closure observes the mutation and sibling closures share one cell (Raku
    /// "a closure captures the container"). The VM boxes these into a
    /// `ContainerRef` at closure-capture time (see `box_captured_lexicals`).
    /// Declaration-only / read-only captures are excluded on purpose: boxing
    /// them is unnecessary and trips ContainerRef-unaware paths.
    pub captured_mutated_locals: Vec<Symbol>,
    /// Subset of `captured_mutated_locals` captured by at least one child closure
    /// whose value **escapes** the creating frame (its `closure_escapes` bit is
    /// set — stored/returned/bound rather than immediately invoked). These
    /// genuinely need a shared `ContainerRef` cell so the escaping closure (and
    /// any siblings) observe mutations even after the declaring frame exits
    /// (Phase 1 / lever C, non-loop case). The VM boxes these regardless of loop
    /// context (see `box_captured_lexicals`). This escape signal replaces the old
    /// `>=2 distinct sibling closures` proxy: it both subsumes the sibling
    /// getter+setter case (both are assigned, so both escape) AND fixes the
    /// single escaping closure (`&f = sub {...}`) that the >=2 proxy missed —
    /// while keeping immediately-invoked closures (`lives-ok {...}` / `map {...}`,
    /// call args / control blocks) non-boxed, avoiding the broad-boxing
    /// perf/correctness regression (see #2749).
    pub needs_cell_locals: Vec<Symbol>,
    /// Own locals captured by an ESCAPING child closure that the creating frame
    /// cannot vouch for (ADR-0055 §7.3 / ADR-0025 slice 2). The invariant every
    /// closure-call merge policy needs is: *an escaping-captured plain scalar is
    /// either **authoritative** (a by-value snapshot is provably exact) or a
    /// shared `ContainerRef` **cell***. `needs_cell_locals` only covers captures
    /// the frame reassigns BY NAME, and the vouch behind
    /// `authoritative_free_vars` additionally refuses two shapes it cannot prove
    /// safe — an in-place container write (`own_container_writes`), and a name
    /// handed to a call where an `is rw` parameter could write it back
    /// (`own_call_arg_sources`). A capture in either shape had NEITHER defence,
    /// which is exactly ADR-0055 §1.2(b): a read-only capture loses to an
    /// unrelated same-named lexical in whatever frame happens to be calling.
    ///
    /// This set is the exact complement of the vouch within the
    /// escaping-captured own set, so the dichotomy becomes exhaustive by
    /// construction. It is a SEPARATE trigger in `box_captured_lexicals`: unlike
    /// `needs_cell_locals` it does NOT require `captured_mutated_locals`
    /// membership (the whole point is the mutation analysis never saw the write).
    ///
    /// SCALARS and `&` code lexicals. The `@`/`%` half of the same complement is
    /// `needs_cell_captured_containers` — same rule, different delivery site.
    ///
    /// `&` used to be in NEITHER set, on the reasoning that "a `Sub` value must
    /// not be boxed, and rebinding `&f` is a name-write the vouch already sees".
    /// The second half of that is exactly backwards: the vouch does see the
    /// name-write, and therefore REFUSES to vouch — leaving nothing behind it.
    /// With no decl-site container cell to fall back on either, a reassigned
    /// `&f` captured by an escaping closure had no defence at all and resolved
    /// by name up the live frame chain (Algorithm::LCS 0.1.1 recursed into the
    /// callee's own same-named `&` parameter until the stack overflowed). The
    /// `Sub` value-kind refusal in `box_captured_lexicals` is likewise lifted
    /// for this trigger only — it is ADR-0025's last unargued "keep", and the
    /// same argument that retired `Package`/`Array`/`Hash` applies to it.
    /// See `t/routines/closure/closure-capture-sub-valued-cell.t`.
    ///
    /// INCLUDES this frame's own parameters. They were excluded when the set
    /// first shipped, because boxing one leaked state between two invocations of
    /// a routine and dropped six Cro::HTTP suites. That diagnosis was one layer
    /// too shallow: the cell itself is per-invocation (every call path installs a
    /// fresh `locals` vector, and the env mirror of the cell is a callee-local
    /// name the return merge drops). What leaked was `box_captured_lexicals`'
    /// *second* publication — into the NAME-KEYED, process-wide `shared_vars`
    /// lane, which is live whenever any thread is running. That lane makes a
    /// cell THE meaning of a bare name program-wide, so a callee's parameter
    /// hijacked an unrelated same-named lexical in the caller. Parameters are
    /// excluded THERE instead (see `CompiledCode::param_locals`), which is the
    /// narrow, true statement: a per-invocation binding must never become a
    /// name's process-wide meaning. See
    /// `news/2026-09/a-captured-parameter-gets-the-cell-too.md`.
    pub needs_cell_unvouched_locals: Vec<Symbol>,
    /// Own container lexicals (`@`/`%`) an escaping child closure captures, plus
    /// those a nested closure rebinds. Every one gets a shared `ContainerRef`
    /// cell at its declaration.
    ///
    /// ADR-16595 rule 1: this used to be only the complement of the ADR-0055
    /// vouch (`needs_cell_unvouched_containers`), on the reasoning that a vouched
    /// capture already resolves to its own binding. That holds on one thread
    /// only. A vouched container (the owning frame never writes it) that a
    /// `tap` or `.then` callback captures and later runs on another thread had
    /// no cell, so that thread could reach it only through the name-keyed
    /// `shared_vars` lane, and only because some unrelated spawn had published
    /// it (`supply-block-nested-whenever-serialize.t`'s `@log`). Thread escape
    /// cannot be decided at compile time, so every escaping capture gets the
    /// cell; the vouch keeps only its single-thread read role
    /// (`authoritative_free_vars`).
    ///
    /// The container lane exists because the hijack `needs_cell_unvouched_locals`
    /// closes is NOT a staleness defect. A container is reference-shared, so the
    /// captured *value* stays live (a post-capture `@a.push` is visible to the
    /// closure, and so is a whole reassignment). The defect is NAME resolution:
    /// the closure-call merge's don't-overwrite default lets a same-named `@a` in
    /// whatever frame happens to be calling supply the binding, and a plain
    /// `Array` capture carries nothing that makes any merge policy prefer the
    /// closure's own. `ContainerRef` is that signal — every merge force-installs
    /// one — so the container half needs the cell for the same reason.
    ///
    /// Delivered at the DECLARATION site (`exec_set_local_op` ->
    /// `box_decl_local_container_cell`), not at each capture like the scalar
    /// lane — EXCEPT for a PARAMETER, which has no declaration store, so that
    /// site never ran for one and it reached neither half of the dichotomy (the
    /// Algorithm::LCS 0.1.1 comparator closed over `lcs`'s `@a`/`@b` parameters
    /// but ran inside `strip-prefix`, whose same-named parameters hold the
    /// REVERSED arrays). A parameter takes its cell from `box_captured_lexicals`
    /// instead, scoped to `code.param_local_slots` so an ordinary `my @a` keeps
    /// the decl site and the cost measured below is unchanged. See
    /// `t/routines/closure/closure-capture-container-arg-cell.t`.
    ///
    /// That is ADR-0039's mechanism, and it is also the only affordable
    /// one: a `@o.shift xx $_` thunk is created once per repetition, so boxing
    /// from `box_captured_lexicals` ran the whole per-free-var loop 720k times
    /// for 1.2k declarations and took `roast/S15-nfg/concat-stable.t` from 2s to
    /// 31s (past its 30s budget). One boxing per declaration costs nothing
    /// measurable.
    ///
    /// One exclusion, measured (see the computation in `compute_free_vars`): a
    /// name any `is <Type>` variable trait in this frame applies to. A typed
    /// container is refused once more at the boxing site itself
    /// (`box_decl_local_container_cell`). It leaves the corresponding capture
    /// hijackable; that residue is
    /// `todo/tickets/typed-container-capture-still-loses-to-a-same-named-caller-array.md`.
    /// A second exclusion, for a name a THREAD-escaping nested closure
    /// captures, was retired once ADR-0068 synchronized the celled store
    /// (`news/2026-09/thread-escaping-container-cell-exclusion-retired.md`).
    pub needs_cell_captured_containers: Vec<Symbol>,
    /// Own locals interpolated into a regex constant of this same frame
    /// (`rx/ $word /`) AND mutated after the regex is constructed. A regex
    /// literal loaded via `OpCode::LoadRegexClosure` closes over its defining
    /// scope's *bindings*, not a value snapshot (`my $x = 1; my $re = rx/ abc
    /// <?{ $x == 2 }> /; $x = 2; "abc" ~~ $re` must match — see
    /// `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md`). Only a
    /// name in this set is boxed into a shared `ContainerRef` cell at capture
    /// time (`capture_regex_closure`); an unmutated capture stays a cheap
    /// by-value snapshot, since nothing can ever change it. Deliberately kept
    /// separate from `needs_cell_locals` (closure-escape driven) and
    /// `needs_cell_named_sub` (named-sub-write driven) — over-boxing an
    /// unrelated same-named local through the wrong signal is the historical
    /// bug class in this area (see the `needs_cell_locals` doc comment above).
    pub needs_cell_regex: Vec<Symbol>,
    /// The subset of this code's own `free_var_syms` whose captured value is
    /// **authoritative**: the CREATING frame declares them as plain lexicals and
    /// provably never mutates them after this closure captured them, so the
    /// by-value snapshot in the closure's env can never go stale.
    ///
    /// Baked by the creator's `compute_free_vars` (which is the only place that
    /// knows its own `captured_mutated` set) into each nested closure it embeds.
    ///
    /// The closure dispatch installs exactly these with OVERWRITE semantics, so a
    /// same-named lexical in whatever frame happens to be calling can no longer
    /// shadow the closure's own binding. Everything else — a capture the creator
    /// mutates (its snapshot may be stale, so the live value must come from the
    /// shared cell or the env chain), a free var inherited from an ancestor rather
    /// than declared by the creator, and all non-plain-lexical names (dynamics,
    /// the topic, `self`, `__mutsu_*`) — keeps the don't-overwrite merge.
    pub authoritative_free_vars: Vec<Symbol>,
    /// The subset of this code's free variables that an ENCLOSING ROUTINE (a
    /// method or sub around this nested `sub`) declares. They are lexically
    /// nearer than a same-named `my` in the surrounding class/package body, so
    /// a read must not resolve to the package store (`package_scope_lexical`)
    /// ahead of the enclosing routine's own binding (#15986).
    pub routine_scoped_free: Vec<Symbol>,
    /// The names that mean an enclosing `my` in this code although its unit
    /// declares a package variable of the name too: a by-name access must not
    /// resolve to that one (#23622).
    pub my_over_our: Vec<Symbol>,
    /// The reverse: the names that mean the package variable in this code
    /// although a `my` further out has the name too (#23622).
    pub our_over_my: Vec<Symbol>,
    /// For the chunk of one class- or role-body statement: the body's own
    /// variables a nested scope of the statement declares again. The routines
    /// of the body, called from that scope, mean the body's (#23622).
    pub shadowed_body_lexicals: Vec<Symbol>,
    /// Locals whose own `my $x = ...` *initializer* creates a closure that
    /// captures `$x` itself — the self-recursive closure (`my $f = -> $n { ...
    /// $f($n-1) ... }`). The capture op runs BEFORE the declaration's store, so
    /// the closure snapshots `$x` while it is still unset; only a shared cell can
    /// carry the value the store is about to write. They are therefore boxed (the
    /// store-after-capture rule adds them to `captured_mutated_locals`), and the
    /// declaration's usual "clear the stale ContainerRef, this is a fresh binding"
    /// step must be SKIPPED for them — that step exists for a loop redeclaration
    /// re-boxing a *previous iteration's* cell, but here the cell was boxed by
    /// this very declaration's initializer, so clearing it orphans the closure's
    /// capture and `$f` reads back as `Any`.
    pub self_capture_decl_locals: Vec<Symbol>,
    /// Set on a CLOSURE's code: the creating frame's self-captured declarations
    /// (`self_capture_decl_locals` there) whose initializer creates this
    /// closure — `$t` for the `{ $t.close }` in `my $t = $s.tap({ $t.close })`.
    /// A callee that runs the closure on another thread (a channel-backed
    /// `.tap`) holds its first call until that declaration's store, so the
    /// closure never observes the name before it is bound (#9590; see
    /// `runtime::decl_gate`).
    pub captures_own_declaration: Vec<Symbol>,
    /// `&`-sigiled lexicals (params like `&x1`, `my &f = ...`) visible in the
    /// ENCLOSING scopes at this closure's definition point, threaded down by
    /// `compile_closure_body` (transitively, so a grandchild still sees an
    /// ancestor's `&`-param). A bare call `x1(...)` records the callee only as a
    /// call opcode's name constant — there is no separate read op — yet at
    /// runtime it resolves against the lexical `&x1` before the global function
    /// registry. `compute_free_vars` uses this set to decide which callee names
    /// are really code-variable reads that must be captured: registering EVERY
    /// called name would bloat `free_var_syms` with `&say` etc. on every closure
    /// (a per-call `free_at_entry` cost), so only names matching a declared
    /// `&`-lexical count.
    pub outer_code_var_names: std::collections::HashSet<String>,
    /// The sigilless names this closure reads from an enclosing scope that
    /// name a type there: a `use` bound them (NativeCall's `Pointer`), or a
    /// `constant` of a type did. A recompile of the body reads them as names,
    /// not as terms holding a value: `Pointer[$_]` parameterizes the type
    /// (#23159).
    pub type_term_names: std::collections::HashSet<String>,
    /// For each scope this chunk calls `EVAL` in, the sorted names of the
    /// lexicals the static scopes around the call declare, including those
    /// declared later in the source (#10511):
    /// rakudo's pads are static, so `EVAL '$y'` before `my $y` in the same
    /// block names a declared variable. The `EVAL` undeclared-variable check
    /// consults it; the run-time env only knows names already declared.
    /// `OpCode::EvalSite` tells which one a call is in (#23883). Empty unless
    /// the chunk calls `EVAL`.
    pub eval_scopes: Vec<EvalScope>,
    /// The lexicals that the routines around this chunk's `EVAL` calls declare
    /// (their parameters and `my`s, and what routines further out declare).
    /// The `EVAL`'d unit reads them as `routine_scoped_free`: a method's
    /// parameter shadows a same-named class-body `my` there too (#21673).
    /// Empty unless the chunk calls `EVAL` inside a routine.
    pub eval_routine_scoped_names: Vec<Symbol>,
    /// `&name` reads (`GetCodeVar`, `CallOnCodeVar`) whose read site the
    /// compiler proved has NO `&name` lexical binding in scope -- no `my &name`,
    /// `&name` parameter or role `&name` type parameter in any scope it can
    /// see -- so the name denotes the routine declared for it, never an env
    /// `&name` entry that only a CALLER's frame bound (#10997). Recorded only
    /// when the compiler saw the read site's whole scope chain
    /// (`Compiler::lexical_scope_known`); empty otherwise, which keeps the
    /// by-name resolution. Read by `Interpreter::imported_amp_over_inherited`.
    pub unscoped_amp_reads: Vec<Symbol>,
    /// The converse of `unscoped_amp_reads`: `&name` reads whose site the
    /// compiler proved sits inside a lexical `&name` binding it can see (a
    /// `for ... -> &name` parameter, a `my &name`), so the env `&name` entry
    /// IS that binding even when the callable it holds was made in another
    /// compunit. Recorded only when `Compiler::lexical_scope_known`. Read by
    /// `Interpreter::imported_amp_over_inherited`.
    pub bound_amp_reads: Vec<Symbol>,
    /// Free variables (names NOT in this code's own locals) that must become a
    /// shared `ContainerRef` cell in whichever *ancestor* frame declares them,
    /// because they are captured-and-mutated by an ESCAPING closure somewhere in
    /// this code's closure subtree. This bubbles the escape signal up through
    /// intermediate NON-escaping closures (e.g. a `map {...}` block — itself an
    /// immediately-invoked call arg — that contains `start { $outer++ }`): the
    /// `start` escapes, so `$outer` needs a cell, but the enclosing `map` block
    /// doesn't escape and would otherwise hide that requirement. The ancestor
    /// that owns the local folds these into its own `needs_cell_locals`
    /// (see `compute_free_vars`).
    pub needs_cell_free_vars: Vec<Symbol>,
    /// True if this code contains any call opcode (function/method/closure
    /// invocation). Set during `emit()`. The closure exit-writeback skip uses
    /// this as the "is this a leaf closure" test: a non-leaf closure may have a
    /// nested call write back an arbitrary captured variable, so it cannot skip
    /// the caller writeback even when its own free variables are unchanged.
    /// Distinct from `has_env_writes`, which lists only *some* call opcodes.
    pub has_calls: bool,
    /// True if this code object directly contains a `once { ... }` (`OnceExpr`).
    /// Set during `emit()`. Callers use it to keep `once`-bearing routines off the
    /// fast/light call paths, which skip the routine clone-id setup the `once`
    /// store keys on (see `once_scope_key`).
    pub has_once: bool,
    /// This is a slot frame's copy of a method body (ADR-18393,
    /// `vm_method_slot_frame::slot_frame_body_code`), built at run time per
    /// call plan and run only in a slot frame. Such a frame has no env overlay
    /// of its own, so nothing in this code may look up a name in the top
    /// overlay as its own (`local_cell_adoption_target`). Never precompiled.
    pub slot_frame_body: bool,
    /// True if this code observes its caller frame: a `callframe`/`callframes`
    /// call, a `CALLER::` pseudo-package read/write op, or a read of `&?BLOCK` /
    /// `&?ROUTINE`. Set during `emit()`.
    /// Such a body must be invoked through a frame-pushing call path
    /// (`push_caller_env`), so the fast/light frameless paths exclude it —
    /// otherwise `callframe(1)`/`CALLER::` resolve against the *grand*-caller.
    /// (Historically this was masked by an unconditional `fn_resolve_gen` bump
    /// after every interpreter-native call, which kept such routines
    /// permanently out of the name-keyed call caches by accident.)
    pub uses_callframe: bool,
    /// Whether this code reads its call's argument capture
    /// (`nqp::usecapture` / `nqp::savecapture`). Set by the compiler. Such
    /// code is kept off the frameless fast/light call paths, and every other
    /// entry records the capture for it (`runtime::call_capture`).
    pub uses_capture: bool,
    /// True if this code calls `samewith` directly. `samewith` re-dispatches
    /// through the interpreter's samewith context stack, which only the full
    /// call paths push, so the light call paths exclude such a body (a plain
    /// `sub f($x) { samewith($x - 1) if $x; ... }` otherwise died with
    /// "samewith called outside of a dispatch context"). Set during `emit()`.
    pub uses_samewith: bool,
    /// True if *this* chunk (or any closure literal nested in it) can reach a
    /// lexical by a name the compile-time free-variable scan cannot see, so a
    /// closure created from it must capture the WHOLE visible env rather than
    /// the filtered upvalue set. Computed by
    /// [`Self::scan_reflective_name_access`].
    ///
    /// The process-global [`REFLECTIVE_NAME_ACCESS_SEEN`] latch answers the
    /// same question for the *program*; this answers it for one chunk, which
    /// is what `capture_closure_env` actually needs. Set during `finalize`.
    pub needs_reflective_capture: bool,
    /// This chunk -- or a closure literal nested in it -- looks a lexical up
    /// by a name known only at run time: `EVAL`, a symbolic `::('$x')` or
    /// `$::($n)`, a pseudo-package (`MY::`, `OUTER::`, `CALLER::`, ...). The
    /// frame of such code gets a static link (ADR-12529 phase 3,
    /// `env::static_link`), and its escaping closures' captured scalars become
    /// cells. Narrower than [`Self::needs_reflective_capture`], which also
    /// covers bodies that merely *run* against the live env by name
    /// (`gather`, `whenever`, a package body) or observe callers
    /// (`callframe`), and must keep seeing the dynamic chain. Set during
    /// `finalize`.
    pub static_name_lookup: bool,
    /// This closure is created in an `EVAL`'d unit's mainline (outside every
    /// routine and closure body of that unit): a reflective capture of it is
    /// the unit's outermost scope (ADR-12529 amendment A1 (c), #18787). Set
    /// by the compiler when it attaches the closure.
    pub eval_mainline_closure: bool,
    /// True if this code directly calls `callsame`/`nextsame`/`callwith`/
    /// `nextwith`. Set during `emit()`. The compiled method fast paths
    /// (`call_compiled_method`/`call_compiled_method_fast`) push a
    /// `SamewithContext` only when this is set, so a plain method call that
    /// never defers pays no per-call String/Vec clone — see
    /// `todo/tickets/callsame-to-native-mu-methods-nil.md` for why an
    /// unconditional push was rejected on hot-path cost grounds.
    pub uses_dispatcher: bool,
    /// True if this code can possibly observe the implicit `*%_` named slurpy
    /// every method signature carries. Computed conservatively while compiling:
    /// set by any string constant that spells `%_` (every `%_` read, index,
    /// flatten or store names it in the constant pool), by any nested closure
    /// body whose own flag is set, by an inner routine/subset declaration
    /// (whose body is not in this code's constant pool), and by the dynamic
    /// escape hatches that can reach a lexical without naming it -- `EVAL`,
    /// symbolic deref (`::('%_')`) and the `CALLER::` ops.
    ///
    /// The method fast paths materialize `%_` -- a `HashMap`, a `String` per
    /// leftover named key and a `Value` hash -- on *every* call; a body that
    /// cannot observe it (e.g. `submethod TWEAK(:$!spec) { }`) built a hash
    /// only to throw it away. Over-approximating is always safe: a false
    /// positive just keeps the old behaviour.
    pub may_observe_named_slurpy: bool,
    /// True if this code, or a closure nested in it, reads `&?ROUTINE`. The
    /// creating frame then binds the enclosing routine into the closure it
    /// builds (`build_closure`), because `&?ROUTINE` is a lexical: a block that
    /// runs after its routine returned (a lazy `map`) still means THAT routine.
    pub reads_routine_magical: bool,
    /// True if this code is the body of a `supply { … }` block — the lambda
    /// `Supply.on-demand` is handed, recognised by its generated emitter
    /// parameter (`__mutsu_supply_emitter_N`, see `rakuast::supply_lower`).
    ///
    /// Such a body is a scope of its own that the caller never re-enters, so the
    /// names it declares with `my` are private to it: they must not be written
    /// back to the caller on exit, and the `whenever` closures created inside it
    /// own them (see `exec_whenever_scope_op`). A `react { … }` block is NOT one
    /// of these — it compiles inline into the enclosing frame, so its `my`
    /// declarations genuinely ARE that frame's lexicals and stay shared. Set
    /// during `compute_needs_env_sync`.
    pub is_supply_block_body: bool,
    /// ADR-0037 Slice 4: for an `EVAL ..., context => $ctx` unit whose `$ctx`
    /// named a *live* routine (`EvalContextRoutineState::Live(Some(id))`),
    /// the resolved registration clone id (`Interpreter::registration_clone_id`)
    /// of that routine. Set once, post-compile, by `compile_block_value_opts`
    /// -- not an `OpCode::Return` payload, to keep `OpCode::Return` itself
    /// payload-free (the `opcode_size_guard` test pins `size_of::<OpCode>()`).
    /// `OpCode::Return`'s exec arm reads this straight off `code` and stamps
    /// it onto the raised `RuntimeError::return_signal` as
    /// `return_target_callable_id`, so the signal unwinds past any
    /// intervening routine boundary to the one this id names (mirroring how
    /// a bare block's `return` already inherits its captured
    /// `__mutsu_callable_id`, see `vm_closure_dispatch.rs`). `None` for every
    /// ordinary (non-EVAL, or EVAL-without-a-live-context-target) chunk.
    pub eval_context_target_callable_id: Option<u64>,
    /// The generated emitter parameter of a `supply { … }` body
    /// (`__mutsu_supply_emitter_N`), interned. `Some` exactly when
    /// `is_supply_block_body`.
    ///
    /// The name is unique per *parse site* but shared by every runtime *instance*
    /// of that site, so the `whenever` closures a body creates must own it — see
    /// `exec_whenever_scope_op`. It has no compiled local slot (a `supply` body's
    /// `locals` is empty), so it cannot be recovered from `locals_sym`.
    pub supply_emitter_sym: Option<Symbol>,
    /// Ordered list of this closure's read-only plain-lexical free variables that
    /// have been promoted to index-based upvalues. Index `i` in this list is the
    /// operand of the `GetUpvalue(i)` ops that `compute_upvalues` rewrites in
    /// `ops`, and the slot the runtime upvalue array (`SubData::upvalues` /
    /// `Interpreter::upvalues`) is built against. Empty for non-closure code and
    /// for closures with no upvalue-eligible free variables. Populated by
    /// `compute_upvalues` (called only for anonymous-closure bodies).
    pub upvalue_syms: Vec<Symbol>,
    /// Names declared with `my` in this body that have NO compiled local slot —
    /// i.e. env-only lexicals emitted via `SetVarDynamic` (e.g. a `my @x`
    /// declared inside a statement-modifier condition like
    /// `next unless my @x = ...`). The scoped-overlay return merges exclude
    /// slotted locals via `code.locals` and the light path also excludes these
    /// via `CompiledFunction::declared_locals`; the method-dispatch merge
    /// (`merge_method_env`) has no `CompiledFunction`, so it consults this set to
    /// avoid leaking a callee's env-only `my` back into a same-named caller
    /// lexical across (self-)recursion. Populated by `compute_needs_env_sync`.
    pub env_only_decls: Vec<String>,
    /// `Symbol` per constant-pool slot (see `const_sym`), interned eagerly when
    /// the chunk is finalized (`compute_needs_env_sync`); `None` for a constant
    /// that is not a string. Reading it is a single indexed load, which is the
    /// point: the lazy predecessor (`OnceLock<Box<[OnceLock<Symbol>]>>`) cost
    /// two `OnceLock` acquires plus a pointer chase on every call, and was 3.5%
    /// of `bench-fib` once ADR-0037 had removed the interns either side of it
    /// (#7739). A chunk that never finalizes keeps an empty table and falls
    /// back to interning, which is what it did before ADR-0037 Slice 1.
    /// `add_constant` keeps it index-aligned past finalize, so a chunk patched
    /// at runtime does not lose the memo for its new slots.
    pub const_syms: Vec<Option<Symbol>>,
    /// Lazily-built attribute-cell key per local slot (see `local_attr_key`):
    /// `Some((bare attribute Symbol, is_private))` when the slot's name is an
    /// attribute twigil (`!x`, `$.x`, `@!a`, …), `None` otherwise. Resolving it
    /// once per chunk keeps the twigil string parse *and* `Symbol::intern` off
    /// the per-access `$!x` / `$.x` read-write path (ADR-0006 §2.4).
    pub local_attr_keys: std::sync::OnceLock<LocalAttrKeys>,
    /// ADR-0121 D3: one inline cache per local slot, remembering which slot of
    /// which class layout the slot's attribute access (`$!x` / `$.x`) last
    /// resolved to. Only attribute slots ever fill theirs.
    pub attr_sites: crate::value::AttrSiteCaches,
    /// ADR-0121 D3: one memo per string constant, remembering the type object
    /// a `GetBareWord` of that constant resolved to, for one registry write
    /// generation (see `Interpreter::exec_get_bare_word_op`).
    pub bareword_sites: crate::value::BarewordSiteCaches,
    /// ADR-11276 §2.5: one memo per string constant, remembering the
    /// built-in method row a `CallMethodMut` naming that constant was answered
    /// from, for one registry write generation (see
    /// `Interpreter::try_method_site_lane`).
    pub method_sites: crate::value::MethodSiteCaches,
    /// Lazily-built index from a routine name to its `sub_decl_plans`
    /// (`value::sub_decl_index`); never encoded.
    pub sub_decl_name_index: crate::value::SubDeclNameIndex,
    /// Lazily-built per-op verdict of the method-site lane's static checks
    /// (`vm_method_site_static`): `true` at a `CallMethod`/`CallMethodMut`
    /// whose name, arity, argument sources and receiver variable leave the
    /// lane free to answer it. Indexed by op position.
    pub method_site_static: std::sync::OnceLock<Box<[bool]>>,
    /// #18028: one memo per string constant, remembering that a `CallFunc`
    /// naming that constant reached the built-in routine's native arm, for
    /// one registry write generation (see `Interpreter::try_native_call_site`).
    pub native_call_sites: crate::value::MethodSiteCaches,
    /// #14371: one memo per string constant, remembering the routine a
    /// `LexImportCall` site naming that constant resolved to, for one
    /// lexical-import-set generation (see `exec_lex_import_call_site`).
    pub lex_import_sites: crate::value::LexImportSiteCaches,
    /// Per-string-constant memo for `SetVarType*`'s constraint resolution
    /// (see [`crate::value::TypeDeclSiteCaches`]).
    pub type_decl_sites: crate::value::TypeDeclSiteCaches,
    /// Lazily-built "this slot's read has no name-shaped guard work" bit per
    /// local slot (see [`CompiledCode::local_read_plain`]). The static half of
    /// both the interpreter's `GetLocal` fast path (#8332) and the JIT's Tier B
    /// inline read (ADR-0004 J4d).
    pub local_read_plain: std::sync::OnceLock<Box<[u8]>>,
    /// Lazily-built "a `++`/`--` may step this slot as a bare native `int`"
    /// bit per local slot (see [`CompiledCode::native_int_step_slot`],
    /// ADR-18357).
    pub native_int_step_slots: std::sync::OnceLock<Box<[bool]>>,
    /// Lazily-built static half of the env-free declaration predicate per
    /// local slot (see [`CompiledCode::env_free_decl_static`]).
    pub env_free_decl_slots: std::sync::OnceLock<Box<[u8]>>,
    /// Lazily-built: the name constants of the `SetVarDynamic` ops that
    /// declare a lean anonymous `state` scalar (see
    /// [`CompiledCode::lean_anon_state_decl`]).
    pub lean_anon_state_decl_names: std::sync::OnceLock<Box<[u32]>>,
    /// Lazily-built: the `stmt_pool` length when every pool body was a
    /// compiled closure literal, else `usize::MAX` (see
    /// [`CompiledCode::stmt_pool_runs_by_name`]).
    pub stmt_pool_closure_len: std::sync::OnceLock<usize>,
    /// [`CompiledCode::self_declared_names`], built on first ask: a lazily
    /// pulled gather body asks on every pull (#19680).
    pub self_declared_names_memo:
        std::sync::OnceLock<std::sync::Arc<rustc_hash::FxHashSet<Symbol>>>,
    /// Lazily-built borrowable method-call shapes, sorted by the `GetLocal`
    /// each starts at (see [`CompiledCode::borrow_call_site`], ADR-19599 D1).
    pub borrow_call_sites: std::sync::OnceLock<borrow_call_sites::BorrowCallSites>,
    /// Raw slots that a *statement- or expression-level* `:=` REBINDS after
    /// their declaration (`$a := 2`, `if $a := f() {}`), recorded by
    /// [`Self::note_rebound_slot`]. It holds no declaration binds and no
    /// plain-assignment tags: it answers
    /// exactly "can this lexical's *binding* change after a closure captured
    /// it". `box_captured_lexicals` reads it to give such a capture a binding
    /// cell (a cell whose content is the variable's container), so a later
    /// rebind swaps what every capturing closure sees without dragging along
    /// a second name `:=`-bound to the old container (#9237, #9207).
    pub rebound_slots: Vec<u32>,
    /// Names a `:=` in this chunk REBINDS without an own slot to record in
    /// [`Self::rebound_slots`] — a free variable rebound from inside a closure
    /// (`my $a; my &c = { $a := $b }`), recorded by
    /// [`Self::note_rebound_name`]. Raw compiler input to
    /// [`Self::free_var_rebinds`].
    pub rebound_free_names: Vec<Symbol>,
    /// Bindings of an ENCLOSING compilation frame this code reaches through a
    /// shadowed `OUTER::` (`sub s { my $x; $OUTER::x = 1 }`), recorded by
    /// `Compiler::outer_capture_key` (#10827). Compile-time only: the creating
    /// compiler turns each entry into an `OpCode::BoxOuterRef` before the
    /// closure/sub creation op, or passes it on to its own creator when the
    /// binding lies further out still.
    pub outer_captures: Vec<OuterCapture>,
    /// The source names of the variable operands of each numeric infix op
    /// (`+ - * / % **`, `== != < <= > >=`), keyed by the op's index in
    /// [`Self::ops`] and sorted by it (ops are only ever appended). Recorded
    /// by [`Self::note_numeric_operand_names`] only when an operand is a plain
    /// variable, so a chunk with no `$x + ...` holds nothing. Read on the cold
    /// path alone -- the "Use of uninitialized value $x of type Any in numeric
    /// context" warning names the variable the way rakudo's does (#9359).
    pub numeric_operand_names: Vec<(u32, [Option<Symbol>; 2])>,
    /// The rakudo spelling (`$x`, `%h{'k'}`, `@a[3]`) of each part of a string
    /// interpolation, keyed by the index of its [`OpCode::StringConcat`] in
    /// [`Self::ops`] and sorted by it. Recorded only when some part is a plain
    /// variable or a literal-subscript element, so most chunks hold nothing.
    /// Read on the cold path alone: the "Use of uninitialized value %h{'k'} of
    /// type Any in string context" warning names the part.
    pub interp_part_names: Vec<(u32, Vec<Option<Symbol>>)>,
    /// Free variables this code or a nested closure REBINDS with `:=` (#9307).
    /// Folded up by `compute_free_vars` until it reaches the chunk that
    /// declares the name, where the name's slots join
    /// [`Self::rebound_slots`]: the declaring frame then gives the capture a
    /// binding cell, so a rebind made inside one closure is seen by the frame
    /// and by every sibling closure over the same variable.
    pub free_var_rebinds: Vec<Symbol>,
    /// This code's static descriptor: its name, an identity, and the
    /// descriptor of the code it was declared in (ADR-21159). `None` only for
    /// a chunk built outside the compiler (a hand-built or decoded-empty
    /// chunk); `nqp::p6staticouter` then answers null.
    pub static_info: Option<std::sync::Arc<crate::static_code_info::StaticCodeInfo>>,
    /// Lazily-built `Symbol` sets over [`free_var_syms`](Self::free_var_syms)
    /// and [`locals_sym`](Self::locals_sym), for `capture_closure_env`'s
    /// membership tests. Both are pure functions of the chunk, but the capture
    /// used to rebuild them (two `HashSet` allocations plus their fills) on
    /// EVERY closure creation — see `capture_free_var_set` / `capture_local_set`.
    pub free_var_sym_set: std::sync::OnceLock<rustc_hash::FxHashSet<Symbol>>,
    pub local_sym_set: std::sync::OnceLock<rustc_hash::FxHashSet<Symbol>>,
    /// Lazily-built: every name this chunk can look up in its env by name,
    /// for [`Self::mentions_name_memo`] (`None` when it cannot be bounded).
    pub mentioned_name_set: std::sync::OnceLock<Option<rustc_hash::FxHashSet<Symbol>>>,
    /// Lazily-built: whether the body reads nothing through its captured env
    /// ([`Self::capture_free_closure`], #22833).
    pub capture_free_closure_memo: std::sync::OnceLock<bool>,
    /// Memo of [`Self::upvalue_only_closure`] (#23858).
    pub upvalue_only_closure_memo: std::sync::OnceLock<bool>,
    /// The inline map/grep plans shared by every closure of a capture-free
    /// body (#22833), by `crate::map_grep_plan_data::shared_plan_index`.
    pub shared_inline_plans: crate::map_grep_plan_data::SharedInlinePlans,
    /// The inline map/grep plans of a capturing closure of this body, keyed
    /// on its capture's shape (ADR-22833 Amendment 1, A1).
    pub shape_inline_plans: crate::map_grep_plan_data::ShapeInlinePlans,
    /// Whether the light closure call can run this body, and what it needs
    /// (#8335, `light_closure_shape`); settled on the first call.
    pub light_closure_shape:
        std::sync::OnceLock<Option<crate::light_closure_shape::LightClosureShape>>,
    /// The twin of a `{ ... $_ ... }` block that reads its topic from a slot
    /// ([`Self::derive_topic_param_code`]); settled by the first `.map` loop
    /// over the block, `None` when the block is not one to run that way.
    pub topic_param_code: std::sync::OnceLock<Option<Arc<CompiledCode>>>,
    /// Whether a `start` body with this code can park its frame on an
    /// `await` (ADR-17790, `runtime::start_task::body_can_park`); settled on
    /// the first `start` of it.
    pub task_park_shape: std::sync::OnceLock<u8>,
    /// Whether a frame of this code can reach an `await` through the routines
    /// it calls (ADR-19820 §5.5, `Interpreter::code_reaches_await`); settled
    /// once final.
    pub task_park_reach: std::sync::OnceLock<bool>,
    /// Whether a frame running this code can reach a `take` of the `gather`
    /// around it (`runtime::task_park_reach`), and whether a routine it calls
    /// can. Memoized; never serialized.
    pub take_reach: std::sync::OnceLock<bool>,
    pub callee_take_reach: std::sync::OnceLock<bool>,
    /// Memo of the native rw map's body classification for a block with
    /// this code (`vm_native_map::native_rw_map_block_shape`): `None` when the
    /// body escapes the native loop, else whether it writes its topic. A
    /// function of the body alone, so each `.map` over a fresh closure of the
    /// same block reads it instead of walking the body again.
    pub native_rw_map_body: std::sync::OnceLock<Option<bool>>,
    /// See [`Self::hands_on_containers`].
    pub hands_on_containers: std::sync::OnceLock<bool>,
    /// Memo of [`Self::capture_hidden_set`].
    pub capture_hidden_set: std::sync::OnceLock<Option<Arc<rustc_hash::FxHashSet<Symbol>>>>,
    /// Lazily-built list of the env keys a closure capture probes by name
    /// instead of finding them by walking a tier -- see
    /// [`Self::capture_probe_keys`].
    pub capture_probe_keys: std::sync::OnceLock<Box<[Symbol]>>,
    /// Memo of [`Self::declares_inner_routines`]: a function of the ops
    /// alone, asked on every method call (`call_compiled_method_fast`).
    pub declares_inner_routines_memo: std::sync::OnceLock<bool>,
    /// Memo of the chunk's plain `my` declarations as (op position, slot), in
    /// op order: what a loop entry releases once a `DESTROY` exists
    /// (`vm_loop_body_release`).
    pub plain_decl_ops_memo: std::sync::OnceLock<Box<[(u32, u32)]>>,
    /// Memo of [`Self::body_name_tokens`] (`vm_role_binding_observers`).
    pub body_name_tokens: std::sync::OnceLock<Option<Box<rustc_hash::FxHashSet<Symbol>>>>,
    /// Lazily-built enum-bare env keys (`enum_bare_key`) of
    /// [`free_var_syms`](Self::free_var_syms) -- see [`Self::free_enum_bare_keys`].
    pub free_enum_bare_keys: std::sync::OnceLock<Box<[Symbol]>>,
    /// Lazily-built, per `SmartMatchExpr` op (keyed by its RHS start): the
    /// names its RHS's regex literals and substitutions can read by name
    /// (`vm_smartmatch_sync`). A pure function of the chunk's ops and
    /// constants, which every execution of the op used to recompute by
    /// re-scanning the RHS and re-parsing each pattern.
    pub smartmatch_rhs_names:
        std::sync::OnceLock<rustc_hash::FxHashMap<usize, Arc<SmartMatchRhsNames>>>,
    /// Lazily-built, per regex-literal constant (keyed by its constant index):
    /// what `capture_regex_closure` asks of the literal's pattern text on
    /// every execution of its `LoadRegexClosure` (see [`RegexLiteralFacts`]).
    pub regex_literal_facts: std::sync::OnceLock<rustc_hash::FxHashMap<u32, RegexLiteralFacts>>,
    /// Lazily-built name indexes over [`locals`](Self::locals) (see
    /// [`LocalSlotIndex`]), so a block exit can find the slots of the handful
    /// of names it has to reset without scanning every local of the frame
    /// (#9170).
    pub local_slot_index: std::sync::OnceLock<LocalSlotIndex>,
    /// Lazily-built `Label` table and `StateVarInit` positions (see
    /// [`crate::op_scan_index`]), so `goto`, label validation and the `state`
    /// reset at a loop statement's entry do not rescan `ops` (#9173).
    pub op_scan_index: std::sync::OnceLock<crate::op_scan_index::OpScanIndex>,
    /// Lazily-built shared body per `stmt_pool` slot (see `closure_body_arc`).
    /// A `SubData`'s body used to be deep-cloned out of the pool on every
    /// closure creation; the `Arc` is built once per slot instead.
    pub stmt_pool_bodies: std::sync::OnceLock<StmtPoolBodies>,
    /// Lazily-built shared signature per `stmt_pool` slot (see
    /// `closure_signature`). The twin of `stmt_pool_bodies` for the other two
    /// pool-owned, immutable parts of a closure literal: a `SubData`'s
    /// `params`/`param_defs` used to be cloned out of the pool on every
    /// creation, which is O(signature) with a fat `ParamDef` element.
    pub stmt_pool_signatures: std::sync::OnceLock<StmtPoolSignatures>,
    /// Lazily-decoded argument-source descriptor per constant-pool slot (see
    /// `Interpreter::decode_arg_sources_shared`): a call site's names are the
    /// same on every execution, so they are decoded once rather than
    /// re-allocated (a vector and a `String` per named argument) per call.
    pub arg_source_decodes: std::sync::OnceLock<ArgSourceDecodes>,
    /// Lazily-built `(slot, readonly-marker key)` of each sigilless parameter
    /// of this routine body (see [`Self::sigilless_param_slots`]).
    pub sigilless_param_slots: std::sync::OnceLock<Box<[(u32, Symbol)]>>,
    /// Per-chunk JIT hotness counter and compiled-entry cache (ADR-0004 J1).
    #[cfg(feature = "jit")]
    pub jit: JitCodeState,
}

/// Name indexes over a chunk's local slots; see [`CompiledCode::local_slot_index`].
#[derive(Clone, Default, Debug)]
pub struct LocalSlotIndex {
    by_sym: rustc_hash::FxHashMap<Symbol, Vec<u32>>,
    by_bare: rustc_hash::FxHashMap<String, Vec<u32>>,
    non_plain: Vec<u32>,
    /// Slots named after a match variable: `/` or a numbered capture (`0`, `1`, ...).
    match_names: Vec<u32>,
    /// Every variable name some `state_locals` key declares: a key
    /// `__state_<pkg>::<name>@<ip>` contributes the text after each `::`, which
    /// answers the old per-execution `key.contains("::<name>@")` scan in one probe.
    state_names: rustc_hash::FxHashSet<String>,
    /// `our_locals` grouped by qualified package name, slots in declaration order.
    our_slots: rustc_hash::FxHashMap<String, Vec<usize>>,
    /// Slots by their `:=` alias env key ([`CompiledCode::alias_sym`]).
    by_alias: rustc_hash::FxHashMap<Symbol, Vec<u32>>,
    /// By constant index: the one local slot the string constant names, or
    /// `u32::MAX` when it names none or several ([`CompiledCode::sole_local_slot_of_const`]).
    sole_slot_by_const: Box<[u32]>,
    /// Whether any slot is a [`CompiledCode::readonly_term_slot`]: `false`
    /// answers [`CompiledCode::names_readonly_term`] without a name probe.
    any_readonly_term: bool,
    /// [`CompiledCode::self_slot`].
    self_slot: Option<u32>,
}

/// A plain user variable name (as opposed to an internal `__mutsu_*` key, a
/// special like `$_`/`$!`/`$/`, or a twigil'd dynamic/attribute): the only kind
/// whose in-block mutation a scope-isolating block (`"{ ... }"`) lets through.
///
/// The BEGIN prologue's lazy-vivification flag of a scope variable
/// (`__begin_vivified_N`, ADR-21236) counts as one: it is the variable's own
/// lexical state, and a first touch inside an interpolation sets it (#21916).
pub fn is_plain_user_var_name(name: &str) -> bool {
    if name.starts_with("__") {
        return name.starts_with("__begin_vivified_");
    }
    let body = name.strip_prefix(['$', '@', '%', '&']).unwrap_or(name);
    if body.starts_with(['*', '!', '.', '?']) || body == "_" {
        return false;
    }
    body.chars()
        .next()
        .is_some_and(|c| c.is_ascii_alphabetic() || c == '_')
}

/// Number of ways in the direct-mapped call-dispatch cache (ADR-0066). A power
/// of two so the index is a mask, and small enough that the whole table lives
/// inline in the `Interpreter` — the point of the structure is that a lookup is
/// ONE dependent load, which any pointer chase to reach the slots would undo.
pub const CALL_IC_WAYS: usize = 128;

/// One monomorphic call-dispatch cache entry (ADR-0066).
///
/// A filled entry records the `CompiledFunction` a callee name resolved to, as
/// a raw address into the `CompiledFns` table it was resolved against. Four
/// tokens, all in this one 32-byte line, have to agree before that address may
/// be used again:
///
/// * `epoch` — `Interpreter::pos_light_ic_epoch`, bumped whenever the
///   name-keyed `pos_light_call_cache` this entry memoises changes at all
///   (including the wholesale clear that a `fn_resolve_gen` change triggers);
/// * `fns_id` — [`CompiledFns::id`], which changes if the table in hand is a
///   different one, or the same one after any mutation;
/// * `name` and `pkg` — the callee symbol and the package the call ran under,
///   which is the full key of the name-keyed cache. The table is direct-mapped
///   on `name`, so two names that collide simply evict each other.
#[derive(Clone, Copy, Default, Debug)]
pub struct CallIcSlot {
    /// 0 = empty; otherwise the `pos_light_ic_epoch` this entry was filled at.
    pub epoch: u64,
    pub fns_id: u64,
    /// `*const Arc<CompiledFunction>` -- the address of the value slot in the
    /// table identified by `fns_id`.
    pub target: usize,
    /// `Symbol::id()` of the callee name this entry resolved.
    pub name: u32,
    /// `Symbol::id()` of the package the call ran under.
    pub pkg: u32,
    /// What a plain call of this name may run directly (ADR-23021 D2):
    /// [`CallIcSlot::PLAIN_NONE`], [`CallIcSlot::PLAIN_KERNEL`] or
    /// [`CallIcSlot::PLAIN_TRIR`]. Set only after the ordinary path itself
    /// ran the call that way, with every name-keyed probe answering "nothing
    /// special"; valid while `epoch` and the two world generations hold.
    pub plain: u8,
    /// The world stamp the plain verdict was taken at (the sum of the
    /// module-visibility, unit-private-names and wrap-table generations).
    pub world_gen: u64,
}

impl CallIcSlot {
    pub const EMPTY: Self = Self {
        epoch: 0,
        fns_id: 0,
        target: 0,
        name: 0,
        pkg: 0,
        plain: Self::PLAIN_NONE,
        world_gen: 0,
    };

    /// No plain verdict: the call takes the ordinary path.
    pub const PLAIN_NONE: u8 = 0;
    /// The callee's native kernel may run directly.
    pub const PLAIN_KERNEL: u8 = 1;
    /// The callee's TRIR body may run directly.
    pub const PLAIN_TRIR: u8 = 2;
    /// The callee's light bind may run directly.
    pub const PLAIN_LIGHT: u8 = 3;

    /// The `fns_id` of a slot whose body the name-keyed cache owns (compiled on
    /// the fly) rather than a table: the slot holds no address, only the plain
    /// verdict, and the front asks that cache for the body. No table has this
    /// id, so no other reader of the slot takes it for a filled one.
    pub const CACHE_OWNED: u64 = u64::MAX;

    /// Which way of the table a callee name maps to.
    #[inline]
    pub fn way(name: crate::symbol::Symbol) -> usize {
        (name.id() as usize) & (CALL_IC_WAYS - 1)
    }
}

/// The per-local-slot attribute-key table of a chunk (see
/// [`CompiledCode::local_attr_keys`]): one entry per slot, `Some((bare attribute
/// `Symbol`, is_private, sigil))` for an attribute twigil and `None` otherwise.
pub type LocalAttrKeys = Box<[Option<(Symbol, bool, char)>]>;

/// The per-`stmt_pool`-slot shared closure body of a chunk (see
/// [`CompiledCode::closure_body_arc`]): one lazily-filled slot per pool entry,
/// each holding the `Arc` every closure created from that entry shares.
pub type StmtPoolBodies = Box<[std::sync::OnceLock<std::sync::Arc<Vec<Stmt>>>]>;

/// The shared signature of one closure-declaring `stmt_pool` slot (see
/// [`CompiledCode::closure_signature`]). Both halves are `Arc`s handed straight
/// to the `SubData` being built, so a creation costs two refcount bumps instead
/// of a deep clone of the whole signature.
#[derive(Debug, Clone)]
pub struct ClosureSignature {
    pub params: std::sync::Arc<Vec<String>>,
    pub param_defs: std::sync::Arc<Vec<crate::ast::ParamDef>>,
    /// The [`crate::value::ParamNameSyms`] every closure built from this
    /// slot shares while it keeps these exact `params`/`param_defs` (#11482).
    /// A closure created per call (`cas $!head, -> $n { ... }` in a method)
    /// otherwise rebuilt the memo on its first call, every time.
    pub param_syms: SharedParamSyms,
}

/// The [`SharedParamSyms`] of the empty signature (a bare block's): one per
/// process, since that memo is the same for every such closure.
pub fn empty_signature_param_syms() -> SharedParamSyms {
    static EMPTY: std::sync::OnceLock<SharedParamSyms> = std::sync::OnceLock::new();
    EMPTY.get_or_init(SharedParamSyms::default).clone()
}

/// The lazily-filled, slot-shared [`crate::value::ParamNameSyms`] of a
/// [`ClosureSignature`].
pub type SharedParamSyms =
    std::sync::Arc<std::sync::OnceLock<std::sync::Arc<crate::value::ParamNameSyms>>>;

/// The per-`stmt_pool`-slot shared signature table of a chunk; see
/// [`CompiledCode::closure_signature`].
/// One call site's decoded argument-source descriptor: the caller-visible
/// source variable name of each argument position, and the compiler-baked
/// local slots of the sources that have one.
#[derive(Debug, Clone)]
pub struct ArgSourceDecode {
    pub names: std::sync::Arc<Vec<Option<String>>>,
    pub slots: Vec<(Symbol, u32)>,
    /// Whether any argument is written `|EXPR` (then the arguments spread).
    pub has_slip: bool,
    /// The variables written `|%h` or `|$h`: argument position, name, slot.
    pub slip_sources: Vec<(usize, String, Option<u32>)>,
    /// The named arguments read from `$_` or a sigilless term
    /// (`f(x => $_)`): position and variable. Such a variable may hold no
    /// container, which is known only when the call runs.
    pub named_maybe_bare: Vec<(usize, crate::symbol::Symbol)>,
    /// `names` with every entry that names one of `slots` dropped: the list a
    /// call passes when all its slotted sources are readonly bindings (the
    /// usual `$o.m($_)` in a `for` loop), built once instead of per call.
    pub names_without_slotted: std::sync::OnceLock<std::sync::Arc<Vec<Option<String>>>>,
}

/// [`CompiledCode::arg_source_decodes`]: one lazily-filled slot per constant.
pub type ArgSourceDecodes = Box<[std::sync::OnceLock<Option<ArgSourceDecode>>]>;

pub type StmtPoolSignatures = Box<[std::sync::OnceLock<ClosureSignature>]>;

/// JIT hotness/entry state carried on each `CompiledCode` (ADR-0004 layer 4).
/// `entry` caches the compiled native entry so the per-call cost once compiled
/// is a single atomic load: 0 = cold (counting), `JIT_ENTRY_BAILOUT` = chunk
/// contains an unsupported opcode (never retry), any other value = the native
/// function pointer. Cloning a chunk resets the state — a clone is a distinct
/// compilation identity (the global fingerprint cache still avoids recompiles).
#[cfg(feature = "jit")]
#[derive(Debug, Default)]
pub struct JitCodeState {
    pub calls: std::sync::atomic::AtomicU32,
    pub entry: std::sync::atomic::AtomicU64,
    /// Per-sub-range JIT state for compound-loop bodies (ADR-0004 J4b
    /// hot-loop entry): `(start, end) -> state`, resolved and populated by
    /// `vm_jit::try_enter_range` on each `run_range` call once the JIT is on.
    /// A linear-scan Vec: chunks hold only a handful of distinct hot ranges.
    pub ranges: std::sync::Mutex<JitRangeTable>,
    /// Lock-free read cache over `ranges` for *settled* sub-ranges (ADR-0004
    /// J4d): once a range's entry word is final (a compiled function pointer
    /// or `JIT_ENTRY_BAILOUT`), it is published here as a write-once
    /// `(key, entry)` pair so the per-iteration `run_range` hook resolves it
    /// with a couple of atomic loads instead of a mutex + linear scan (which
    /// profiled at ~12% of a hot numeric loop). `key` packs
    /// `(start << 32 | end) + 1` (never 0, so 0 = empty slot); the writer
    /// stores `entry` before releasing `key`, and readers acquire `key` first,
    /// so a visible key implies a visible entry. Slots are claimed under the
    /// `ranges` mutex; ranges beyond the fixed capacity simply stay on the
    /// mutex path (correct, just slower).
    pub range_cache: [(std::sync::atomic::AtomicU64, std::sync::atomic::AtomicU64); 4],
    /// The routine's native int kernel, when it has one (ADR-19288).
    pub kernel: kernel_slot::KernelSlot,
    /// The chunk's loop kernels, per loop op (ADR-19288 D5).
    pub loop_kernels: kernel_slot::LoopKernelTable,
    /// The chunk's type feedback for the specializing tier (ADR-22739 D2).
    pub spec: spec_profile::SpecProfile,
    /// The chunk's frameless form when it is a small pure closure
    /// (ADR-22739 S4).
    pub leaf: leaf_closure::LeafSlot,
}

/// The per-chunk range table: `(start, end)` keys to shared range states.
#[cfg(feature = "jit")]
pub type JitRangeTable = Vec<((u32, u32), std::sync::Arc<JitRangeState>)>;

/// Hotness counter and compiled-entry cache for one `[start, end)` opcode
/// sub-range (a compound loop's body/cond), same encoding as the chunk-level
/// `JitCodeState` (`entry`: 0 = cold, `JIT_ENTRY_BAILOUT` = rejected, other =
/// native function pointer).
#[cfg(feature = "jit")]
#[derive(Debug, Default)]
pub struct JitRangeState {
    pub calls: std::sync::atomic::AtomicU32,
    pub entry: std::sync::atomic::AtomicU64,
}

#[cfg(feature = "jit")]
impl Clone for JitCodeState {
    fn clone(&self) -> Self {
        Self::default()
    }
}

/// Dedup key for the constant pool (ADR-0006 §2.4).
///
/// Only *value-identical-is-indistinguishable* scalars are keyed: two `Str`
/// constants with the same text are interchangeable, whereas a container or an
/// Instance has an observable identity and must keep its own slot (they simply
/// get no key and are always pushed).
///
/// `Num` is keyed by its bit pattern, so `0.0` and `-0.0` stay distinct slots
/// and NaN never dedups against anything (`to_bits` of two NaNs may differ,
/// and a NaN key would never be looked up by an equal key anyway).
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub enum ConstKey {
    Int(i64),
    Num(u64),
    Str(Arc<crate::value::StrBody>),
    Bool(bool),
    Rat(i64, i64),
}

impl ConstKey {
    fn of(value: &Value) -> Option<Self> {
        match value.view() {
            ValueView::Int(i) => Some(ConstKey::Int(i)),
            ValueView::Num(n) => Some(ConstKey::Num(n.to_bits())),
            ValueView::Str(s) => Some(ConstKey::Str(Arc::clone(&s))),
            ValueView::Bool(b) => Some(ConstKey::Bool(b)),
            ValueView::Rat(n, d) => Some(ConstKey::Rat(n, d)),
            _ => None,
        }
    }
}

impl Default for CompiledCode {
    // Cost: O(1).
    fn default() -> Self {
        Self::new()
    }
}

impl CompiledCode {
    /// Whether `err` is a `succeed` that must unwind past this code's call
    /// boundary instead of becoming its return value (see
    /// [`Self::succeed_passes_through`]).
    // Cost: O(1).
    pub fn lets_succeed_through(&self, err: &crate::value::RuntimeError) -> bool {
        err.is_succeed_call() || self.succeed_passes_through && err.is_succeed()
    }

    /// True when this body declares a routine (`sub`/`subset`) directly in its
    /// own scope (not inside a nested `BlockScope`, which restores the
    /// registry itself) — such a routine is lexical to this body and must be
    /// unregistered when the body returns unless it escapes via the return
    /// value. Shared by `CompiledFunction::detect_inner_subs` (the sub/closure
    /// call paths) and method dispatch (`vm_method_dispatch.rs`), which has no
    /// `CompiledFunction` wrapper of its own to cache this on.
    // Cost: O(ops) on the first call per code, O(1) after (memoized).
    pub fn declares_inner_routines(&self) -> bool {
        *self
            .declares_inner_routines_memo
            .get_or_init(|| self.scan_declares_inner_routines())
    }

    // Cost: O(ops).
    fn scan_declares_inner_routines(&self) -> bool {
        self.ops.iter().any(|op| match op {
            OpCode::RegisterDecl(idx) => match self.decl_plans.get(*idx as usize) {
                // A frame-lexical routine (ADR-0113) never enters the
                // registry, so there is nothing to take away on return.
                Some(CompiledDeclPlanRef::Sub(plan)) => !self.is_frame_lexical_sub_plan(*plan),
                _ => false,
            },
            OpCode::RegisterSubset { .. } => true,
            _ => false,
        })
    }

    /// The sub-declaration plans of this chunk named `name`, in declaration
    /// order (a `multi` family has several).
    // Cost: O(k) expected, k = plans of that name, through the lazily built
    // name index; O(p), p = plans, on the first call or when plans were added
    // after the index was built.
    pub fn sub_decl_plans_named(
        &self,
        name: Symbol,
    ) -> impl Iterator<Item = &CompiledSubDeclPlan> + '_ {
        let indexed = self.sub_decl_name_index.plans_named(
            self.sub_decl_plans.len(),
            || self.sub_decl_plans.iter().map(|p| p.name).collect(),
            name,
        );
        let (indexed, walk) = match indexed {
            Some(idxs) => (Some(idxs), None),
            None => (
                None,
                Some(self.sub_decl_plans.iter().filter(move |p| p.name == name)),
            ),
        };
        indexed
            .into_iter()
            .flatten()
            .filter_map(|&i| self.sub_decl_plans.get(i as usize))
            .chain(walk.into_iter().flatten())
    }

    /// Whether any sub-declaration plan of this chunk has a static view
    /// (`CompiledSubDeclPlan::static_view_slots`). `true` when unsure (plans
    /// were added after the answer was cached), so callers fall back to the
    /// name lookup.
    // Cost: O(1) expected; O(p), p = plans, on the first call.
    #[inline]
    pub fn may_declare_static_view_routine(&self) -> bool {
        !self.sub_decl_plans.is_empty()
            && self
                .sub_decl_name_index
                .any_static_view(self.sub_decl_plans.len(), || {
                    self.sub_decl_plans
                        .iter()
                        .any(|p| !p.static_view_slots.is_empty())
                })
    }

    /// Whether sub-declaration plan `plan_idx` is a frame-lexical routine
    /// (ADR-0113).
    pub fn is_frame_lexical_sub_plan(&self, plan_idx: u32) -> bool {
        self.sub_decl_plans
            .get(plan_idx as usize)
            .is_some_and(|plan| plan.frame_lexical.is_some())
    }

    /// The frame-lexical routine (ADR-0113) a bare call to `name` in this
    /// chunk denotes, if any.
    #[inline]
    pub fn lexical_routine(&self, name: Symbol) -> Option<FrameLexicalRef> {
        if self.lexical_routines.is_empty() {
            return None;
        }
        self.lexical_routines
            .iter()
            .find(|r| r.name == name)
            .copied()
    }

    /// The frame-lexical routine a bare call naming constant `name_idx`
    /// denotes: a mainline block's own routine when the site is inside that
    /// block (ADR-20766), else the chunk-wide one of
    /// [`Self::lexical_routine`].
    // Cost: O(b + l), b = block-scoped entries, l = chunk-wide entries (both
    // short lists, empty for almost every chunk).
    #[inline]
    pub fn lexical_routine_at(&self, name_idx: u32) -> Option<FrameLexicalRef> {
        if !self.block_lexical_routines.is_empty()
            && let Some((_, r)) = self
                .block_lexical_routines
                .iter()
                .find(|(idx, _)| *idx == name_idx)
        {
            return Some(*r);
        }
        if self.lexical_routines.is_empty() {
            return None;
        }
        self.lexical_routine(self.const_sym(name_idx))
    }

    pub fn remap_sub_decl_compiled_routine_keys(
        &mut self,
        remap: &rustc_hash::FxHashMap<Symbol, Symbol>,
    ) {
        for plan in &mut self.sub_decl_plans {
            for key in &mut plan.compiled_routine_keys {
                if let Some(remapped) = remap.get(key) {
                    *key = *remapped;
                }
            }
        }
        for plan in &mut self.proto_decl_plans {
            if let Some(key) = &mut plan.compiled_routine_key
                && let Some(remapped) = remap.get(key)
            {
                *key = *remapped;
            }
        }
        // ADR-0019 D3-8a: a class/role method body's main-pass-compiled key
        // (`CompiledMethodDecl::compiled_routine_key`) lives one level deeper
        // than a sub's, inside each declaration plan's `method_decls`. Nested
        // compilation-unit import must keep these in step with the sub/proto
        // keys above, or a class/role declared inside an `EVAL`'d or
        // otherwise-imported unit would carry a stale key pointing at nothing
        // in the merged `CompiledFns` table.
        for plan in &mut self.class_decl_plans {
            for method in &mut plan.method_decls {
                if let Some(key) = &mut method.compiled_routine_key
                    && let Some(remapped) = remap.get(key)
                {
                    *key = *remapped;
                }
            }
        }
        for plan in &mut self.role_decl_plans {
            for method in &mut plan.method_decls {
                if let Some(key) = &mut method.compiled_routine_key
                    && let Some(remapped) = remap.get(key)
                {
                    *key = *remapped;
                }
            }
        }
        for nested in &mut self.closure_compiled_codes {
            Arc::make_mut(nested).remap_sub_decl_compiled_routine_keys(remap);
        }
    }

    /// The local slots a threaded `for` body (`ops[start..end]`) reads or
    /// writes but does not declare itself: the lexicals every worker batch
    /// shares, as opposed to the per-iteration ones.
    // Cost: O(b + l), b = ops of the body, l = locals of the frame.
    pub fn threaded_body_shared_slots(&self, start: usize, end: usize) -> Vec<usize> {
        let end = end.min(self.ops.len());
        let start = start.min(end);
        let mut touched = vec![false; self.locals.len()];
        self.mark_name_access_slots(start, end, &mut touched);
        self.mark_local_access_slots(start, end, &mut touched);
        // An atomic operator (`$n⚛++`) takes its variable by reference.
        for op in &self.ops[start..end] {
            if let OpCode::WrapVarRef { slot, .. } = op
                && let Some(shared) = touched.get_mut(*slot as usize)
            {
                *shared = true;
            }
        }
        // A closure the body creates (`$lock.protect: { $n++ }`) runs on the
        // worker too, so the frame lexicals it captures are shared as well.
        for op in &self.ops[start..end] {
            for cc_idx in Self::op_closure_code_idxs(op) {
                let Some(nested) = self.closure_compiled_codes.get(cc_idx as usize) else {
                    continue;
                };
                for sym in &nested.free_var_syms {
                    for (slot, local) in self.locals.iter().enumerate() {
                        if sym.with_str(|s| s.trim_start_matches('$') == local.as_str()) {
                            touched[slot] = true;
                        }
                    }
                }
            }
        }
        // Names the body declares itself are per-iteration, not shared.
        let declared_in_body: std::collections::HashSet<usize> = self.ops[start..end]
            .iter()
            .filter_map(|op| match op {
                OpCode::SetLocalDecl { slot, .. } => Some(*slot as usize),
                _ => None,
            })
            .collect();
        touched
            .iter()
            .enumerate()
            .filter(|(slot, hit)| **hit && !declared_in_body.contains(slot))
            .map(|(slot, _)| slot)
            .collect()
    }

    fn mark_name_access_slots(&self, start: usize, end: usize, slots: &mut [bool]) {
        self.mark_name_access_slots_with(start, end, slots, true);
    }

    /// [`Self::mark_name_access_slots`]; with `slotted_incdec` false, an
    /// `++`/`--` that carries its slot is not counted as a by-name access.
    // Cost: O(n * l), n = ops in range, l = locals of this chunk.
    fn mark_name_access_slots_with(
        &self,
        start: usize,
        end: usize,
        slots: &mut [bool],
        slotted_incdec: bool,
    ) {
        let end = end.min(self.ops.len());
        for op in &self.ops[start.min(end)..end] {
            if !slotted_incdec
                && matches!(
                    op,
                    OpCode::PostIncrement(_, Some(_))
                        | OpCode::PostDecrement(_, Some(_))
                        | OpCode::PreIncrement(_, Some(_))
                        | OpCode::PreDecrement(_, Some(_))
                )
            {
                continue;
            }
            let name_idx = match op {
                OpCode::GetGlobal(idx, _)
                | OpCode::GetLexFree { name_idx: idx, .. }
                | OpCode::GetLexFreeDeferred { name_idx: idx, .. }
                | OpCode::BindLocalScalar {
                    lex_free: true,
                    name_idx: idx,
                    ..
                }
                | OpCode::GetGlobalDeferred(idx, _)
                | OpCode::SetGlobal(idx, _)
                | OpCode::SetUpvalue { name_idx: idx, .. }
                | OpCode::SetGlobalRaw { name_idx: idx, .. }
                | OpCode::PostIncrement(idx, _)
                | OpCode::PostDecrement(idx, _)
                | OpCode::PreIncrement(idx, _)
                | OpCode::PreDecrement(idx, _)
                | OpCode::GetArrayVar(idx)
                | OpCode::GetHashVar(idx)
                | OpCode::AssignExpr(idx, _)
                | OpCode::TopicDotAssign(idx)
                | OpCode::IndexAssignExprNested { name_idx: idx, .. }
                | OpCode::IndexAssignDeepNested { name_idx: idx, .. }
                | OpCode::MultiDimIndexAssignNested { name_idx: idx, .. }
                | OpCode::MultiDimIndexAssign { name_idx: idx, .. } => Some(*idx),
                OpCode::AtomicCompoundVar { name_idx, .. } => Some(*name_idx),
                _ => None,
            };
            let Some(name_idx) = name_idx else { continue };
            let Some(ValueView::Str(name)) = self.constants.get(name_idx as usize).map(Value::view)
            else {
                continue;
            };
            for (slot, local) in self.locals.iter().enumerate() {
                if local == name.as_str() {
                    slots[slot] = true;
                }
            }
        }
    }

    /// The scalar source variables op `op_idx` binds an element to by name:
    /// the names in the source list an `IndexBindValue` takes from the
    /// `LoadConst` before it, and the argument sources of a `BIND-POS` /
    /// `BIND-KEY` call. Aggregates and element sources (`\0idx\0`) are left
    /// out: the bind resolves those through other paths.
    // Cost: O(s), s = the op's sources.
    fn element_bind_source_names(&self, op_idx: usize, op: &OpCode) -> Vec<String> {
        let sources_idx = match op {
            OpCode::IndexBindValue => match op_idx.checked_sub(1).map(|i| &self.ops[i]) {
                Some(OpCode::LoadConst(idx)) => Some(*idx),
                _ => None,
            },
            OpCode::CallMethod {
                name_idx,
                arg_sources_idx: Some(sources),
                ..
            }
            | OpCode::CallMethodMut {
                name_idx,
                arg_sources_idx: Some(sources),
                ..
            } if matches!(
                self.constants.get(*name_idx as usize).map(Value::view),
                Some(ValueView::Str(method)) if method.starts_with("BIND-")
            ) =>
            {
                Some(*sources)
            }
            _ => None,
        };
        let Some(ValueView::Array(items, ..)) = sources_idx
            .and_then(|idx| self.constants.get(idx as usize))
            .map(Value::view)
        else {
            return Vec::new();
        };
        items
            .iter()
            .filter_map(|item| match item.view() {
                ValueView::Str(name) => Some(name.to_string()),
                ValueView::Pair(name, _) => Some(name.clone()),
                _ => None,
            })
            .filter(|name| !name.contains('\0') && !name.starts_with(['@', '%', '&']))
            .collect()
    }

    /// Mark the slots the ops in `start..end` declare: a `my`/`our`
    /// declaration's own slot, and every slot carrying a name a
    /// `SetVarDynamic` there declares.
    // Cost: O(r * l), r = ops in the range, l = locals of the chunk.
    fn mark_declared_slots(&self, start: usize, end: usize, slots: &mut [bool]) {
        let end = end.min(self.ops.len());
        for op in &self.ops[start.min(end)..end] {
            match op {
                OpCode::SetLocalDecl { slot, .. } | OpCode::DeclareOurScalar { slot, .. } => {
                    if let Some(needed) = slots.get_mut(*slot as usize) {
                        *needed = true;
                    }
                }
                OpCode::SetVarDynamic {
                    name_idx,
                    local_slot,
                    ..
                } => {
                    if let Some(needed) = local_slot.and_then(|slot| slots.get_mut(slot as usize)) {
                        *needed = true;
                    }
                    let Some(ValueView::Str(name)) =
                        self.constants.get(*name_idx as usize).map(Value::view)
                    else {
                        continue;
                    };
                    let bare = name.strip_prefix('$').unwrap_or(name.as_str());
                    for (slot, local) in self.locals.iter().enumerate() {
                        if local == name.as_str() || local == bare {
                            slots[slot] = true;
                        }
                    }
                }
                _ => {}
            }
        }
    }

    /// Mark the slots a slotless `SetVarDynamic` in `start..end` names (see
    /// [`Self::mark_declared_slots`], whose by-name half this is).
    // Cost: O(r * l), r = ops in the range, l = locals of the chunk.
    fn mark_slots_named_by_slotless_decls(&self, start: usize, end: usize, slots: &mut [bool]) {
        let end = end.min(self.ops.len());
        for op in &self.ops[start.min(end)..end] {
            if let OpCode::SetVarDynamic {
                name_idx,
                local_slot: None,
                ..
            } = op
                && let Some(ValueView::Str(name)) =
                    self.constants.get(*name_idx as usize).map(Value::view)
            {
                let bare = name.strip_prefix('$').unwrap_or(name.as_str());
                for (slot, local) in self.locals.iter().enumerate() {
                    if local == name.as_str() || local == bare {
                        slots[slot] = true;
                    }
                }
            }
        }
    }

    fn mark_local_access_slots(&self, start: usize, end: usize, slots: &mut [bool]) {
        let end = end.min(self.ops.len());
        for op in &self.ops[start.min(end)..end] {
            // A fused `:=` (ADR-9291 D3) writes its target and reads its source.
            let pair = match op {
                OpCode::StrCmpLocals { left, right, .. } => Some([*left, *right]),
                OpCode::BindLocalScalar { target, source, .. }
                | OpCode::BindLocalAggregate { target, source, .. } => Some([*target, *source]),
                OpCode::BindLocalValue { target, .. } => Some([*target, *target]),
                _ => None,
            };
            if let Some(pair) = pair {
                for slot in pair {
                    if let Some(needed) = slots.get_mut(slot as usize) {
                        *needed = true;
                    }
                }
                continue;
            }
            let slot = match op {
                OpCode::GetLocal(slot)
                | OpCode::GetLocalRaw(slot)
                | OpCode::ReadonlyParamLocal(slot)
                | OpCode::StrEqLocalConst { slot, .. }
                | OpCode::SetLocal(slot)
                | OpCode::SetLocalRaw(slot)
                | OpCode::AssignExprLocal(slot)
                | OpCode::AssignThroughLocal(slot)
                | OpCode::LocalHoldsContainer(slot)
                // Reads AND writes its slot, so it counts as an access on both
                // halves of every scan that asks about one.
                | OpCode::ConcatAssignLocal(slot, _)
                | OpCode::StateVarInit(slot, _) => Some(*slot),
                OpCode::GetLocalMetaAssign { slot, .. }
                | OpCode::StepThroughLocal { slot, .. }
                | OpCode::SetLocalDecl { slot, .. }
                | OpCode::GetCodeVarLocal { slot, .. } => Some(*slot),
                OpCode::CallOnCodeVar {
                    local_slot: Some(slot),
                    ..
                } => Some(*slot),
                _ => None,
            };
            if let Some(needed) = slot.and_then(|slot| slots.get_mut(slot as usize)) {
                *needed = true;
            }
        }
    }

    /// Whether `slot` is one a package or class body of this chunk declares
    /// itself (a `PackageScope`'s `own_slots_idx`): a lexical of that body,
    /// not of the unit mainline, though its slot lives in the mainline frame.
    // Cost: O(o + s), o = ops of the chunk, s = slots the bodies list. Asked
    // only by a BEGIN-time capture of a mainline slot.
    pub fn is_package_body_own_slot(&self, slot: usize) -> bool {
        self.ops.iter().any(|op| {
            let OpCode::PackageScope { own_slots_idx, .. } = op else {
                return false;
            };
            self.constants
                .get(*own_slots_idx as usize)
                .and_then(Value::as_list_items)
                .is_some_and(|items| {
                    items
                        .iter()
                        .filter_map(Value::as_int)
                        .any(|s| usize::try_from(s) == Ok(slot))
                })
        })
    }

    /// Mark the slots a `PackageScope` body binds itself (its
    /// `own_slots_idx`), which its exit must restore so they do not leak out
    /// of the block. Many ops write a slot without naming it the way
    /// [`Self::mark_local_access_slots`] sees (`DeclareOurScalar`, a by-name
    /// `update_local_if_exists`), so this is what keeps the set sound.
    // Cost: O(s), s = the listed slots.
    fn mark_package_body_own_slots(&self, own_slots_idx: u32, slots: &mut [bool]) {
        let Some(items) = self
            .constants
            .get(own_slots_idx as usize)
            .and_then(Value::as_list_items)
        else {
            return;
        };
        for slot in items.iter().filter_map(Value::as_int) {
            if let Some(marked) = usize::try_from(slot).ok().and_then(|s| slots.get_mut(s)) {
                *marked = true;
            }
        }
    }

    fn mark_same_named_slot_peers(&self, slots: &mut [bool]) {
        let selected_names: std::collections::HashSet<&str> = slots
            .iter()
            .enumerate()
            .filter(|(_, selected)| **selected)
            .map(|(slot, _)| self.locals[slot].as_str())
            .collect();
        for (slot, name) in self.locals.iter().enumerate() {
            if selected_names.contains(name.as_str()) {
                slots[slot] = true;
            }
        }
    }

    fn mark_closure_parent_slots(&self, cc_idx: u32, slots: &mut [bool]) {
        let Some(cc) = self.closure_compiled_codes.get(cc_idx as usize) else {
            return;
        };
        for (idx, sym) in cc.free_var_syms.iter().enumerate() {
            // A self-referential stored body can be analyzed while its binding
            // initializer is still being compiled (`my @a := gather { ... @a
            // ... }`), leaving the baked parent slot absent even though the
            // declaration slot is already present in this frame. Resolve that
            // exact same-name slot here; it is still a per-consumer slot, not a
            // frame-wide fallback.
            let slot = cc
                .free_var_parent_slots
                .get(idx)
                .copied()
                .flatten()
                .map(|slot| slot as usize)
                .or_else(|| sym.with_str(|name| self.locals.iter().rposition(|n| n == name)));
            if let Some(needed) = slot.and_then(|slot| slots.get_mut(slot)) {
                *needed = true;
            }
        }
    }

    pub fn new() -> Self {
        Self {
            ops: Vec::new(),
            op_lines: Vec::new(),
            emit_line: 0,
            constants: Vec::new(),
            const_index: rustc_hash::FxHashMap::default(),
            handler_snapshot: Default::default(),
            stmt_pool: Vec::new(),
            sub_decl_plans: Vec::new(),
            class_decl_plans: Vec::new(),
            role_decl_plans: Vec::new(),
            proto_decl_plans: Vec::new(),
            token_decl_plans: Vec::new(),
            proto_token_plans: Vec::new(),
            decl_plans: Vec::new(),
            trir_call_sites: Vec::new(),
            reduction_specs: Vec::new(),
            locals: Vec::new(),
            locals_sym: Vec::new(),
            binding_descs: Vec::new(),
            pending_declared_constraints: rustc_hash::FxHashMap::default(),
            state_locals: Vec::new(),
            our_locals: Vec::new(),
            param_bind_names: Vec::new(),
            scalar_bind_locals: Vec::new(),
            param_local_slots: Vec::new(),
            param_locals: rustc_hash::FxHashSet::default(),
            readonly_code_params: rustc_hash::FxHashSet::default(),
            readonly_loop_params: rustc_hash::FxHashSet::default(),
            fixed_container_locals: rustc_hash::FxHashSet::default(),
            readonly_loop_param_candidates: Vec::new(),
            lex_scopes: Vec::new(),
            closure_compiled_codes: Vec::new(),
            compiled_fns: None,
            source_file: crate::unit_source_file::current(),
            package: None,
            atomic_env_sync_locals: Vec::new(),
            atomic_target_syms: rustc_hash::FxHashSet::default(),
            rw_arg_env_sync_syms: rustc_hash::FxHashSet::default(),
            named_arg_specs: Vec::new(),
            closure_escapes: Vec::new(),
            is_routine: false,
            lexically_in_routine: false,
            method_fatal_pragma: false,
            return_written_type: None,
            return_spec_capture_free: false,
            return_spec_cache: Default::default(),
            param_types_capture_free: false,
            param_type_cache: Default::default(),
            fatalize_calls: false,
            caller_topic_dynamic: false,
            succeed_passes_through: false,
            reads_topic: false,
            uses_routine_state: false,
            sets_routine_state: false,
            mentions_native_scalar_type_name: false,
            has_once: false,
            slot_frame_body: false,
            frame_needs_memo: Default::default(),
            uses_callframe: false,
            uses_capture: false,
            uses_samewith: false,
            needs_reflective_capture: false,
            static_name_lookup: false,
            eval_mainline_closure: false,
            uses_dispatcher: false,
            may_observe_named_slurpy: false,
            reads_routine_magical: false,
            source_line: None,
            is_pointy_block: false,
            is_whatever_code: false,
            whatever_source: None,
            is_hidden_from_backtrace: false,
            pointy_alias_param: false,
            immutable_topic: false,
            topic_site_decided: false,
            declarator_doc: None,
            writes_topic: false,
            declared_in_routine: false,
            outer_is_unit: false,
            unit_mainline: false,
            owed_arg_masks: Vec::new(),
            compound_store_sites: Vec::new(),
            subscript_target_sites: Vec::new(),
            declared_in_block: false,
            unit_hidden_lexicals: None,
            reads_args_array: false,
            reads_args_hash: false,
            has_env_writes: false,
            may_capture_outer_vars: false,
            needs_env_sync: Vec::new(),
            state_meta_unread: Vec::new(),
            state_env_free: Vec::new(),
            env_consumer_slots: EnvConsumerSlots::default(),
            dup_named_locals: Vec::new(),
            has_dup_named_locals: false,
            multi_scope_slots: std::collections::HashSet::new(),
            shadowed_slots: Vec::new(),
            block_scope_protected_slots: rustc_hash::FxHashMap::default(),
            is_supply_block_body: false,
            eval_context_target_callable_id: None,
            supply_emitter_sym: None,
            my_declared_sym: rustc_hash::FxHashSet::default(),
            dynamic_declared_sym: rustc_hash::FxHashSet::default(),
            dynamic_toplevel_declared_sym: rustc_hash::FxHashSet::default(),
            my_declared_enum_sym: rustc_hash::FxHashSet::default(),
            enclosing_enum_key_syms: rustc_hash::FxHashSet::default(),
            for_loop_param_syms: rustc_hash::FxHashSet::default(),
            expr_declared_syms: rustc_hash::FxHashSet::default(),
            free_var_syms: Vec::new(),
            lexical_import_chains: Vec::new(),
            enclosing_import_chain: Vec::new(),
            enclosing_import_regions: Vec::new(),
            enclosing_routine_decls: Vec::new(),
            enclosing_set_decl_marks: Vec::new(),
            eval_site_chains: Vec::new(),
            free_var_parent_slots: Vec::new(),
            upvalue_parent_slots: Vec::new(),
            outer_ref_names: Vec::new(),
            free_var_writes: Vec::new(),
            forced_free_var_syms: Vec::new(),
            forced_free_var_writes: Vec::new(),
            block_shadow_ranges: Vec::new(),
            free_var_container_writes: Vec::new(),
            free_var_call_arg_syms: Vec::new(),
            named_sub_captures: Vec::new(),
            lexical_routines: Vec::new(),
            block_lexical_routines: Vec::new(),
            amp_shadowed_calls: Vec::new(),
            routine_shadowed_calls: Vec::new(),
            lexsub_refs: Vec::new(),
            code_var_upvalue_reads: Vec::new(),
            upvalue_index_candidates: Vec::new(),
            deferred_root_syms: Vec::new(),
            var_reflected_slots: Vec::new(),
            lexical_subtree: false,
            inner_routine_escape: InnerRoutineEscape::Returned,
            nested_routine_free_reads: Vec::new(),
            bounded_lazy_decl_plans: Vec::new(),
            lazy_body_env_sync_slots: Vec::new(),
            lazy_decl_reads: Vec::new(),
            nested_routine_free_writes: Vec::new(),
            nested_sub_written_free: Vec::new(),
            needs_cell_named_sub: Vec::new(),
            needs_cell_ref_capture_slots: Vec::new(),
            container_ref_capture_syms: Vec::new(),
            needs_cell_named_sub_free: Vec::new(),
            escaping_our_sub_captures: Vec::new(),
            needs_cell_escaping_our_sub: Vec::new(),
            needs_cell_escaping_our_sub_free: Vec::new(),
            escaping_our_env_params: Vec::new(),
            captured_mutated_locals: Vec::new(),
            needs_cell_locals: Vec::new(),
            needs_cell_unvouched_locals: Vec::new(),
            needs_cell_captured_containers: Vec::new(),
            needs_cell_regex: Vec::new(),
            authoritative_free_vars: Vec::new(),
            routine_scoped_free: Vec::new(),
            my_over_our: Vec::new(),
            our_over_my: Vec::new(),
            shadowed_body_lexicals: Vec::new(),
            self_capture_decl_locals: Vec::new(),
            captures_own_declaration: Vec::new(),
            outer_code_var_names: std::collections::HashSet::new(),
            type_term_names: std::collections::HashSet::new(),
            eval_scopes: Vec::new(),
            eval_routine_scoped_names: Vec::new(),
            unscoped_amp_reads: Vec::new(),
            bound_amp_reads: Vec::new(),
            needs_cell_free_vars: Vec::new(),
            has_calls: false,
            upvalue_syms: Vec::new(),
            env_only_decls: Vec::new(),
            const_syms: Vec::new(),
            local_attr_keys: std::sync::OnceLock::new(),
            attr_sites: Default::default(),
            bareword_sites: Default::default(),
            method_sites: Default::default(),
            sub_decl_name_index: Default::default(),
            method_site_static: std::sync::OnceLock::new(),
            native_call_sites: Default::default(),
            lex_import_sites: Default::default(),
            type_decl_sites: Default::default(),
            local_read_plain: std::sync::OnceLock::new(),
            native_int_step_slots: std::sync::OnceLock::new(),
            env_free_decl_slots: std::sync::OnceLock::new(),
            lean_anon_state_decl_names: std::sync::OnceLock::new(),
            stmt_pool_closure_len: std::sync::OnceLock::new(),
            self_declared_names_memo: std::sync::OnceLock::new(),
            borrow_call_sites: std::sync::OnceLock::new(),
            rebound_slots: Vec::new(),
            rebound_free_names: Vec::new(),
            outer_captures: Vec::new(),
            numeric_operand_names: Vec::new(),
            interp_part_names: Vec::new(),
            free_var_rebinds: Vec::new(),
            static_info: None,
            free_var_sym_set: std::sync::OnceLock::new(),
            local_sym_set: std::sync::OnceLock::new(),
            mentioned_name_set: std::sync::OnceLock::new(),
            capture_free_closure_memo: std::sync::OnceLock::new(),
            upvalue_only_closure_memo: std::sync::OnceLock::new(),
            shared_inline_plans: Default::default(),
            shape_inline_plans: Default::default(),
            light_closure_shape: std::sync::OnceLock::new(),
            topic_param_code: std::sync::OnceLock::new(),
            task_park_shape: std::sync::OnceLock::new(),
            task_park_reach: std::sync::OnceLock::new(),
            take_reach: std::sync::OnceLock::new(),
            callee_take_reach: std::sync::OnceLock::new(),
            native_rw_map_body: std::sync::OnceLock::new(),
            hands_on_containers: std::sync::OnceLock::new(),
            capture_hidden_set: std::sync::OnceLock::new(),
            capture_probe_keys: std::sync::OnceLock::new(),
            declares_inner_routines_memo: std::sync::OnceLock::new(),
            plain_decl_ops_memo: std::sync::OnceLock::new(),
            body_name_tokens: std::sync::OnceLock::new(),
            free_enum_bare_keys: std::sync::OnceLock::new(),
            smartmatch_rhs_names: std::sync::OnceLock::new(),
            regex_literal_facts: std::sync::OnceLock::new(),
            local_slot_index: std::sync::OnceLock::new(),
            op_scan_index: std::sync::OnceLock::new(),
            stmt_pool_bodies: std::sync::OnceLock::new(),
            stmt_pool_signatures: std::sync::OnceLock::new(),
            arg_source_decodes: std::sync::OnceLock::new(),
            sigilless_param_slots: std::sync::OnceLock::new(),
            #[cfg(feature = "jit")]
            jit: JitCodeState::default(),
        }
    }

    /// Number of attribute inline-cache words of this chunk: one per local
    /// slot (a `$!x` access by slot), then one per constant (an `@!x` / `%!x`
    /// store by name, whose `SetGlobal` operand is that constant).
    // Cost: O(1).
    #[inline]
    pub fn attr_site_words(&self) -> usize {
        self.locals.len() + self.constants.len()
    }

    /// The attribute inline-cache word of the `SetGlobal` whose name is
    /// constant `name_idx` (see [`Self::attr_site_words`]).
    // Cost: O(1).
    #[inline]
    pub fn global_attr_site(&self, name_idx: u32) -> usize {
        self.locals.len() + name_idx as usize
    }

    /// The attribute-cell key of local slot `idx`, or `None` when that slot is
    /// not an attribute twigil. Built once per chunk (see `local_attr_keys`): the
    /// VM's `$!x` / `$.x` read and write paths would otherwise re-parse the
    /// twigil and re-intern the bare name on every access.
    #[inline]
    pub fn local_attr_key(&self, idx: usize) -> Option<(Symbol, bool, char)> {
        let slots = self.local_attr_keys.get_or_init(|| {
            self.locals
                .iter()
                .map(|name| {
                    crate::value::attr_twigil_base(name).map(|(bare, is_private)| {
                        let sigil = crate::value::attr_twigil_sigil(name).unwrap_or('$');
                        (Symbol::intern(bare), is_private, sigil)
                    })
                })
                .collect()
        });
        slots.get(idx).copied().flatten()
    }

    /// Whether local slot `idx` is a private aggregate attribute (`@!x`,
    /// `%!x`), whose slot holds the instance's own container (ADR-18356 D2).
    // Cost: O(1) (the memoized `local_attr_key` table).
    #[inline]
    pub fn is_private_aggregate_attr_slot(&self, idx: usize) -> bool {
        matches!(self.local_attr_key(idx), Some((_, true, '@' | '%')))
    }

    /// Whether local slot `idx` is a *statically plain* read: one where every
    /// guard `exec_get_local_op_inner` runs before it reaches the slot is
    /// decided by the slot's NAME alone, and decided against. Rejected shapes:
    ///
    /// - attribute slots (`$!x` / `$.x` / a bare sigilless attr): the arm reads
    ///   `self`'s shared cell, resolved through [`Self::local_attr_key`];
    /// - `!` / `.` twigil names: shared-var dirty probes and accessor aliases;
    /// - `@` / `%` containers: the atomic-lane and cross-thread shared-snapshot
    ///   probes are keyed on the sigil.
    ///
    /// Everything a *name* cannot decide — a `$CALLER::x :=` alias, an atomic
    /// variable, a shared cell, a sigilless alias table — is the dynamic half,
    /// and is what [`crate::local_read_names::possible`] answers.
    ///
    /// Memoized per chunk for the same reason [`Self::local_attr_key`] is: this
    /// runs on the single most frequent opcode in the VM, and the byte tests
    /// plus the attribute-key probe are a pure function of the chunk.
    #[inline]
    pub fn local_read_plain(&self, idx: usize) -> bool {
        matches!(
            self.local_read_class(idx),
            LOCAL_READ_PLAIN_SCALAR | LOCAL_READ_PLAIN_SCALAR_PARAM_SHADOW
        )
    }

    /// [`Self::local_read_plain`], and also none of the arms `GetLocal`
    /// runs *before* its scalar fast path applies by the slot alone: not a
    /// slot frame's attribute read (an attribute slot is never plain) and not
    /// a sigilless parameter shadowing a forced free var. The rest of that
    /// fast path's conditions are runtime facts the caller checks (#20170).
    // Cost: O(1) (memoized per chunk with `local_read_plain`).
    #[inline]
    pub fn local_read_front_plain(&self, idx: usize) -> bool {
        self.local_read_class(idx) == LOCAL_READ_PLAIN_SCALAR
    }

    /// Whether local slot `idx` is an `@` / `%` container whose read the NAME
    /// decides the same way [`Self::local_read_plain`] decides a scalar's,
    /// except for the two sigil-keyed probes: the atomic-lane and the
    /// thread-clone shared-snapshot reads. Those are runtime facts (an atomic
    /// lane entry exists in the process; this interpreter is a thread clone),
    /// so the caller checks them per read; everything else -- no attribute
    /// key, no `!`/`.` twigil -- is settled here (#19286).
    // Cost: O(1) (memoized per chunk with `local_read_plain`).
    pub fn local_read_plain_aggregate(&self, idx: usize) -> bool {
        matches!(
            self.local_read_class(idx),
            LOCAL_READ_PLAIN_AGGREGATE | LOCAL_READ_PLAIN_USER_ARRAY | LOCAL_READ_PLAIN_USER_HASH
        )
    }

    /// Whether slot `idx` is a [`Self::local_read_plain_aggregate`] slot that is
    /// also a plain user `@` lexical (`env::is_plain_user_lexical`) this chunk
    /// declares, and not an `our` or `state` variable: the chunk-settled half
    /// of the lean element store's conditions (#19285).
    // Cost: O(1) (memoized per chunk with `local_read_plain`).
    #[inline]
    pub fn lean_element_store_slot(&self, idx: usize) -> bool {
        self.local_read_class(idx) == LOCAL_READ_PLAIN_USER_ARRAY
    }

    /// The `%` twin of [`Self::lean_element_store_slot`].
    // Cost: O(1) (memoized per chunk with `local_read_plain`).
    pub fn lean_hash_store_slot(&self, idx: usize) -> bool {
        self.local_read_class(idx) == LOCAL_READ_PLAIN_USER_HASH
    }

    /// The memoized read class of slot `idx`: not plain, a plain scalar, or a
    /// plain aggregate (see the two predicates above).
    // Cost: O(1) after the first call per chunk; O(L * (o + s)) once, L =
    // locals, o / s = the chunk's `our` / `state` locals (a handful).
    #[inline]
    fn local_read_class(&self, idx: usize) -> u8 {
        let slots: &[u8] = match self.local_read_plain.get() {
            Some(slots) => slots,
            None => self.local_read_classes_init(),
        };
        slots.get(idx).copied().unwrap_or(LOCAL_READ_NOT_PLAIN)
    }

    /// The first call's half of [`Self::local_read_class`]: classify every
    /// local once, out of line, so the memoized read stays small enough to
    /// inline across the crate boundary (ADR-22524 D4).
    // Cost: O(L * (o + s)) once per chunk; see `local_read_class`.
    #[cold]
    #[inline(never)]
    fn local_read_classes_init(&self) -> &[u8] {
        self.local_read_plain.get_or_init(|| {
            (0..self.locals.len())
                .map(|i| {
                    if self.local_attr_key(i).is_some() {
                        return LOCAL_READ_NOT_PLAIN;
                    }
                    match self.locals[i].as_bytes().first() {
                        Some(b'!') | Some(b'.') => LOCAL_READ_NOT_PLAIN,
                        Some(sigil @ (b'@' | b'%'))
                            if self.declares_slot(i)
                                && crate::env::is_plain_user_lexical(&self.locals[i])
                                && !self.our_locals.iter().any(|(s, _)| *s == i)
                                && !self.state_locals.iter().any(|(s, _)| *s == i) =>
                        {
                            if *sigil == b'@' {
                                LOCAL_READ_PLAIN_USER_ARRAY
                            } else {
                                LOCAL_READ_PLAIN_USER_HASH
                            }
                        }
                        Some(b'@') | Some(b'%') => LOCAL_READ_PLAIN_AGGREGATE,
                        _ if self.local_sym(i).is_some_and(|sym| {
                            self.forced_free_var_syms.contains(&sym)
                                && self.param_locals.contains(&sym)
                        }) =>
                        {
                            LOCAL_READ_PLAIN_SCALAR_PARAM_SHADOW
                        }
                        _ => LOCAL_READ_PLAIN_SCALAR,
                    }
                })
                .collect()
        })
    }

    /// Record `slot` (when present) as rebound after its declaration — see
    /// [`Self::rebound_slots`]. Deduplicated: the consumer probes it once per
    /// boxed capture.
    pub fn note_rebound_slot(&mut self, slot: Option<u32>) {
        if let Some(slot) = slot
            && !self.rebound_slots.contains(&slot)
        {
            self.rebound_slots.push(slot);
        }
    }

    /// Record the operand variable names of the numeric infix op about to be
    /// emitted at the next op index -- see [`Self::numeric_operand_names`].
    pub fn note_numeric_operand_names(&mut self, names: [Option<Symbol>; 2]) {
        if names.iter().any(Option::is_some) {
            self.numeric_operand_names
                .push((self.ops.len() as u32, names));
        }
    }

    /// Record the part names of the string interpolation about to be emitted at
    /// the next op index -- see [`Self::interp_part_names`].
    pub fn note_interp_part_names(&mut self, names: Vec<Option<Symbol>>) {
        if names.iter().any(Option::is_some) {
            self.interp_part_names.push((self.ops.len() as u32, names));
        }
    }

    /// The part names recorded for the `StringConcat` at `ip` (empty when none).
    // Cost: O(log n), n = interpolations with a named part in this chunk.
    pub fn interp_part_names_at(&self, ip: usize) -> &[Option<Symbol>] {
        match self
            .interp_part_names
            .binary_search_by_key(&(ip as u32), |(at, _)| *at)
        {
            Ok(i) => &self.interp_part_names[i].1,
            Err(_) => &[],
        }
    }

    /// The operand variable names recorded for the numeric op at `ip`.
    // Cost: O(log n), n = numeric ops with a variable operand in this chunk.
    pub fn numeric_operand_names_at(&self, ip: usize) -> [Option<Symbol>; 2] {
        match self
            .numeric_operand_names
            .binary_search_by_key(&(ip as u32), |(at, _)| *at)
        {
            Ok(i) => self.numeric_operand_names[i].1,
            Err(_) => [None, None],
        }
    }

    /// Record `name` as rebound by a `:=` that has no own slot for it — see
    /// [`Self::rebound_free_names`].
    pub fn note_rebound_name(&mut self, name: &str) {
        let sym = Symbol::intern(name);
        if !self.rebound_free_names.contains(&sym) {
            self.rebound_free_names.push(sym);
        }
    }

    /// The decoded argument-source descriptor at `constants[idx]`, built once
    /// per slot by `decode` (`None` when the constant is no descriptor).
    // Cost: O(1) after the first call for a slot; O(a) for it, a = arguments.
    pub fn arg_source_decode(
        &self,
        idx: usize,
        decode: impl FnOnce() -> Option<ArgSourceDecode>,
    ) -> Option<std::borrow::Cow<'_, ArgSourceDecode>> {
        let slots = self.arg_source_decodes.get_or_init(|| {
            (0..self.constants.len())
                .map(|_| std::sync::OnceLock::new())
                .collect()
        });
        match slots.get(idx) {
            Some(slot) => slot
                .get_or_init(decode)
                .as_ref()
                .map(std::borrow::Cow::Borrowed),
            // The pool grew after the side table was sized: decode uncached.
            None => decode().map(std::borrow::Cow::Owned),
        }
    }

    /// The local slot of each sigilless parameter in `params` (this body's own
    /// signature) that has one, with the interned
    /// `__mutsu_sigilless_readonly::<name>` key the general binder writes for
    /// it. Built once per body, on the first call that asks; a name declared
    /// twice in the body has no single slot and is left out.
    // Cost: O(1) after the first call; the first is O(p * l), p = params,
    // l = locals.
    pub fn sigilless_param_slots(&self, params: &[crate::ast::ParamDef]) -> &[(u32, Symbol)] {
        self.sigilless_param_slots.get_or_init(|| {
            params
                .iter()
                .filter(|pd| pd.sigilless && !pd.name.is_empty())
                .filter_map(|pd| {
                    let storage = pd.storage_name();
                    let sym = Symbol::lookup(&storage)?;
                    let slot = self.locals_sym.iter().position(|&s| s == sym)?;
                    if self.dup_named_locals.get(slot).copied().unwrap_or(true) {
                        return None;
                    }
                    Some((
                        slot as u32,
                        crate::meta_ns::MetaNs::SigillessReadonly.key(sym),
                    ))
                })
                .collect()
        })
    }

    /// The shared body of the closure declaration at `stmt_pool[idx]`, built
    /// once per slot. `Stmt::SubDecl`/`Stmt::Block` bodies live in the pool and
    /// are never mutated through the `SubData` that carries them, so every
    /// closure created from this slot can share one `Arc` instead of deep-cloning
    /// the `Vec<Stmt>`. That clone was O(body size) on a path that runs once per
    /// `.map({...})` CALL: ~5.9us per creation for a 29-statement block.
    ///
    /// `extract` yields the body for the two closure-declaring statement kinds;
    /// any other pool entry (never asked for here) shares an empty body.
    pub fn closure_body_arc(&self, idx: usize) -> std::sync::Arc<Vec<Stmt>> {
        let extract = |i: usize| -> std::sync::Arc<Vec<Stmt>> {
            match self.stmt_pool.get(i) {
                Some(Stmt::SubDecl { body, .. }) => std::sync::Arc::new(body.clone()),
                Some(Stmt::Block(body)) => std::sync::Arc::new(body.clone()),
                _ => std::sync::Arc::new(Vec::new()),
            }
        };
        let slots = self.stmt_pool_bodies.get_or_init(|| {
            (0..self.stmt_pool.len())
                .map(|_| std::sync::OnceLock::new())
                .collect()
        });
        match slots.get(idx) {
            Some(slot) => slot.get_or_init(|| extract(idx)).clone(),
            // The pool grew after the side table was sized (a chunk still being
            // built): fall back to an uncached clone rather than mis-indexing.
            None => extract(idx),
        }
    }

    /// The shared signature of the closure declaration at `stmt_pool[idx]`,
    /// built once per slot — the `closure_body_arc` treatment applied to the
    /// other two pool-owned, immutable parts of a closure literal.
    ///
    /// A `SubData`'s `params`/`param_defs` are never mutated after
    /// construction, so every closure created from a slot can share one `Arc`
    /// pair instead of deep-cloning the signature. That clone was O(signature
    /// size) on the once-per-`.map({...})`-CALL path, and `ParamDef` is fat: an
    /// 8-parameter pointy block paid ~1100 instructions *per extra parameter*
    /// on every creation.
    ///
    /// A `Stmt::Block` slot has no declared signature; its `params` are the
    /// block's implicit placeholder variables (`$^a`, `@_`, …), which
    /// `collect_placeholders_shallow` derives by walking — and then sorting —
    /// the body. That is a pure function of the pool entry too, so it is cached
    /// here rather than recomputed per creation. `MakeBlockClosure` deliberately
    /// does NOT use this: a block closure takes no placeholder signature, and
    /// asks for `value::empty_params()` instead.
    pub fn closure_signature(&self, idx: usize) -> ClosureSignature {
        let extract = |i: usize| -> ClosureSignature {
            match self.stmt_pool.get(i) {
                Some(Stmt::SubDecl {
                    params, param_defs, ..
                }) => ClosureSignature {
                    params: std::sync::Arc::new(params.clone()),
                    param_defs: std::sync::Arc::new(param_defs.clone()),
                    param_syms: SharedParamSyms::default(),
                },
                Some(Stmt::Block(body)) => ClosureSignature {
                    params: std::sync::Arc::new(crate::ast::collect_placeholders_shallow(body)),
                    param_defs: crate::value::empty_param_defs(),
                    param_syms: SharedParamSyms::default(),
                },
                _ => ClosureSignature {
                    params: crate::value::empty_params(),
                    param_defs: crate::value::empty_param_defs(),
                    param_syms: SharedParamSyms::default(),
                },
            }
        };
        let slots = self.stmt_pool_signatures.get_or_init(|| {
            (0..self.stmt_pool.len())
                .map(|_| std::sync::OnceLock::new())
                .collect()
        });
        match slots.get(idx) {
            Some(slot) => slot.get_or_init(|| extract(idx)).clone(),
            // The pool grew after the side table was sized (a chunk still being
            // built): fall back to an uncached build rather than mis-indexing.
            // Same guard as `closure_body_arc`.
            None => extract(idx),
        }
    }

    /// Whether a frame running this chunk is marked to skip its callers for
    /// a lexical (ADR-12529 phase 3, `env::static_link`): a routine declared
    /// at program scope, whose lexical outer is the program scope.
    // Cost: O(1).
    #[inline]
    pub fn links_frame_to_unit(&self) -> bool {
        self.outer_is_unit
    }

    /// This chunk's free variables as a `Symbol` set, built once. The closure
    /// capture (`capture_closure_env`) tests membership per env key, and used to
    /// `collect()` this set afresh on every closure creation.
    pub fn capture_free_var_set(&self) -> &rustc_hash::FxHashSet<Symbol> {
        self.free_var_sym_set
            .get_or_init(|| self.free_var_syms.iter().copied().collect())
    }

    /// Whether a lookup by name in this chunk's body can reach the env key
    /// `key`: `None` when that cannot be bounded (the body names lexicals
    /// reflectively, or creates closures, whose own constants this chunk does
    /// not carry), else whether `key` is one of its free variables or locals, a string
    /// constant (a type, bareword or routine name an op carries) or that
    /// constant's `&name` form. Memoized per chunk.
    // Cost: O(1) after the first call, which is O(f + c), f = free
    // variables, c = constants.
    pub fn mentions_name_memo(&self, key: Symbol) -> Option<bool> {
        self.mentioned_names().map(|set| set.contains(&key))
    }

    /// Every name a lookup in this chunk's body can reach -- the set
    /// [`Self::mentions_name_memo`] answers from -- or `None` when that cannot
    /// be bounded. Memoized per chunk.
    // Cost: O(1) after the first call, which is O(f + c), f = free
    // variables, c = constants.
    pub fn mentioned_names(&self) -> Option<&rustc_hash::FxHashSet<Symbol>> {
        self.mentioned_name_set
            .get_or_init(|| {
                if self.needs_reflective_capture
                    || self.static_name_lookup
                    || !self.closure_compiled_codes.is_empty()
                {
                    return None;
                }
                let mut set: rustc_hash::FxHashSet<Symbol> =
                    self.free_var_syms.iter().copied().collect();
                // A local the frame seeds from the env (`LocalInit::Outer`).
                set.extend(self.capture_local_set().iter().copied());
                for v in &self.constants {
                    if let ValueView::Str(s) = v.view() {
                        set.insert(Symbol::intern(s.as_str()));
                        set.insert(Symbol::intern(&format!("&{}", s.as_str())));
                    }
                }
                for name in &self.outer_ref_names {
                    set.insert(Symbol::intern(name));
                }
                Some(set)
            })
            .as_ref()
    }

    /// Whether `name` is mentioned by this chunk: one of its free variables, or
    /// a string constant (a type, bareword or routine name an op carries).
    // Cost: O(c), c = constants of the chunk.
    pub fn mentions_name(&self, name: &Symbol) -> bool {
        self.capture_free_var_set().contains(name)
            || name.with_str(|n| {
                self.constants
                    .iter()
                    .any(|v| matches!(v.view(), ValueView::Str(s) if s.as_str() == n))
            })
    }

    /// The enum-bare env keys (`enum_bare_key`) of this chunk's free variables.
    // Cost: O(f) once per chunk (f = free variables), O(1) afterwards.
    pub fn free_enum_bare_keys(&self) -> &[Symbol] {
        self.free_enum_bare_keys.get_or_init(|| {
            // A bareword term is not a free variable, so the names this chunk
            // (or a closure nested in it) reads as `GetBareWord` count too.
            let mut names: std::collections::HashSet<Symbol> =
                self.free_var_syms.iter().copied().collect();
            self.collect_bareword_names(&mut names);
            names
                .into_iter()
                .map(|sym| {
                    sym.with_str(|s| {
                        Symbol::intern(&format!("{}{s}", crate::meta_ns::ENUM_BARE_PREFIX))
                    })
                })
                .collect()
        })
    }

    fn collect_bareword_names(&self, names: &mut std::collections::HashSet<Symbol>) {
        for op in &self.ops {
            if let OpCode::GetBareWord(idx, _)
            | OpCode::GetBareWordOverScalar(idx, _)
            | OpCode::GetTypeCapture(idx) = op
                && let Some(ValueView::Str(name)) =
                    self.constants.get(*idx as usize).map(Value::view)
            {
                let sym = Symbol::intern(&name);
                if !crate::qualified::is_qualified(sym) {
                    names.insert(sym);
                }
            }
        }
        for nested in &self.closure_compiled_codes {
            nested.collect_bareword_names(names);
        }
    }

    pub fn capture_probe_keys(&self) -> &[Symbol] {
        self.capture_probe_keys.get_or_init(|| {
            let mut keys = Vec::new();
            for &sym in &self.free_var_syms {
                if sym.flags() & crate::symbol::flags::PLAIN_USER_LEXICAL == 0 {
                    continue;
                }
                keys.push(sym);
                sym.with_str(|name| {
                    for prefix in crate::symbol::SHADOW_META_PREFIXES {
                        keys.push(Symbol::intern(&format!("{prefix}{name}")));
                    }
                });
            }
            keys.into_boxed_slice()
        })
    }

    /// This chunk's own local/parameter names as a `Symbol` set, built once.
    /// The capture drops a same-named enclosing binding for each of these (a
    /// WhateverCode's `_` param must not inherit the creating frame's topic), and
    /// used to `collect()` a `HashSet<&str>` over `locals` per closure creation.
    /// `locals_sym` is the interned twin of `locals`, so `Symbol` membership is
    /// exactly string membership — without hashing the string.
    pub fn capture_local_set(&self) -> &rustc_hash::FxHashSet<Symbol> {
        self.local_sym_set.get_or_init(|| {
            // A hand-built chunk that never ran `compute_locals_sym` has an
            // empty `locals_sym` (see `local_sym`), so intern from `locals` in
            // that case rather than silently returning an empty set.
            if self.locals_sym.len() == self.locals.len() {
                self.locals_sym.iter().copied().collect()
            } else {
                self.locals.iter().map(|s| Symbol::intern(s)).collect()
            }
        })
    }

    /// The system names this chunk's own parameters and locals shadow — the
    /// ones a closure capture of it must not inherit from its creating scope
    /// (`capture_keeps`'s own-locals rule), plus their `__mutsu_type::`
    /// shadows, which that rule decides by their subject. `None` when there
    /// are none. The layered capture hides these from its shared layers
    /// ([`crate::env::Env::layered_capture`]); a plain user lexical is never in
    /// a layer, so it is not listed.
    pub fn capture_hidden_set(&self) -> Option<&Arc<rustc_hash::FxHashSet<Symbol>>> {
        self.capture_hidden_set
            .get_or_init(|| {
                let free = self.capture_free_var_set();
                let mut hidden = rustc_hash::FxHashSet::default();
                for &sym in self.capture_local_set() {
                    if sym.flags() & crate::symbol::flags::PLAIN_USER_LEXICAL != 0
                        || free.contains(&sym)
                    {
                        continue;
                    }
                    hidden.insert(sym);
                    sym.with_str(|name| {
                        for prefix in crate::symbol::SHADOW_META_PREFIXES {
                            hidden.insert(Symbol::intern(&format!("{prefix}{name}")));
                        }
                    });
                }
                (!hidden.is_empty()).then(|| Arc::new(hidden))
            })
            .as_ref()
    }

    /// The `Symbol` for the string constant at `idx`, read out of the
    /// `const_syms` table built at finalize time. Keeps `Symbol::intern` (a
    /// thread-local hash lookup) off the per-call dispatch path: method names
    /// are string constants that would otherwise be re-interned on every
    /// `CallMethod`.
    #[inline]
    pub fn const_sym(&self, idx: u32) -> Symbol {
        if let Some(Some(sym)) = self.const_syms.get(idx as usize) {
            return *sym;
        }
        // The table is empty (a hand-built chunk that never finalized), or the
        // constant was appended after finalize. Intern directly; this also
        // carries the "not a string constant" assertion.
        self.intern_const_sym(idx as usize)
    }

    /// Intern the string constant at `i` without consulting `const_syms`. Kept
    /// out of line so that inlining `const_sym` into a dispatch site copies only
    /// the indexed load, not `Symbol::intern`'s hash probe.
    #[cold]
    #[inline(never)]
    fn intern_const_sym(&self, i: usize) -> Symbol {
        match self.constants[i].view() {
            ValueView::Str(s) => Symbol::intern(s.as_str()),
            _ => unreachable!("expected string constant"),
        }
    }

    /// Build [`CompiledCode::const_syms`]. Called from `compute_needs_env_sync`,
    /// which is where a chunk is finalized, so the per-call read below never has
    /// to check whether the table exists.
    fn compute_const_syms(&mut self) {
        self.const_syms = self
            .constants
            .iter()
            .map(|c| match c.view() {
                ValueView::Str(s) => Some(Symbol::intern(s.as_str())),
                _ => None,
            })
            .collect();
    }

    /// Scan opcodes to detect if this code references outer-scope variables
    /// that aren't method-local (attributes, params, or special vars).
    pub fn compute_may_capture_outer_vars(&mut self) {
        if self.reads_outer_vars() {
            self.may_capture_outer_vars = true;
        }
    }

    /// Whether this code reads or writes an outer-scope variable by name
    /// (`GetGlobal` and kin on a name that is not its own local, an
    /// attribute, a dynamic or a special variable). See
    /// [`Self::may_capture_outer_vars`].
    // Cost: O(n), n = ops.
    /// Whether this chunk builds a closure (a nested sub, pointy block or
    /// block closure), reaches a routine by name (a call, `&name`, a bare
    /// word, a lexical-import site) other than the dispatch keywords that
    /// work on the running dispatch frame, or has a constant naming `name`
    /// (bare or as `&name`): any of these could reach a routine through a
    /// name its declaring scope answers rather than the running frame.
    // Cost: O(ops + constants).
    pub fn makes_closure_or_names(&self, name: &str) -> bool {
        const DISPATCH_KEYWORDS: [&str; 6] = [
            "callsame", "nextsame", "callwith", "nextwith", "samewith", "lastcall",
        ];
        let by_name = |idx: u32| {
            !matches!(self.constants.get(idx as usize).map(Value::view),
                Some(ValueView::Str(s)) if DISPATCH_KEYWORDS.contains(&s.as_str()))
        };
        self.ops.iter().any(|op| match op {
            OpCode::MakeAnonSub(..)
            | OpCode::MakeAnonSubParams(..)
            | OpCode::MakeLambda(..)
            | OpCode::MakeBlockClosure(..)
            | OpCode::LexImportCall { .. }
            | OpCode::LexImportInfix { .. }
            | OpCode::LexImportMeta { .. }
            | OpCode::LexImportBuiltinOp { .. }
            | OpCode::CallFuncNamed { .. }
            | OpCode::InfixFunc { .. }
            | OpCode::GetCodeVar(_)
            | OpCode::GetBareWord(..)
            | OpCode::GetBareWordOverScalar(..) => true,
            OpCode::CallFunc { name_idx, .. } | OpCode::CallOnCodeVar { name_idx, .. } => {
                by_name(*name_idx)
            }
            _ => false,
        }) || self.constants.iter().any(|c| {
            matches!(c.view(), ValueView::Str(s)
                if s.as_str() == name || s.as_str().strip_prefix('&') == Some(name))
        })
    }

    pub fn reads_outer_vars(&self) -> bool {
        let locals_set: std::collections::HashSet<&str> =
            self.locals.iter().map(|s| s.as_str()).collect();
        for op in &self.ops {
            let name_idx = match op {
                OpCode::GetGlobal(idx, _)
                | OpCode::GetLexFree { name_idx: idx, .. }
                | OpCode::GetLexFreeDeferred { name_idx: idx, .. }
                | OpCode::BindLocalScalar {
                    lex_free: true,
                    name_idx: idx,
                    ..
                }
                | OpCode::GetGlobalDeferred(idx, _)
                | OpCode::SetGlobal(idx, _)
                | OpCode::SetUpvalue { name_idx: idx, .. }
                | OpCode::SetGlobalRaw { name_idx: idx, .. }
                | OpCode::PostIncrement(idx, _)
                | OpCode::PostDecrement(idx, _)
                | OpCode::PreIncrement(idx, _)
                | OpCode::PreDecrement(idx, _)
                | OpCode::GetArrayVar(idx)
                | OpCode::GetHashVar(idx) => Some(*idx),
                OpCode::AssignExpr(idx, _) | OpCode::TopicDotAssign(idx) => Some(*idx),
                _ => None,
            };
            if let Some(idx) = name_idx
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
            {
                let name = name.as_str();
                if locals_set.contains(name) {
                    continue;
                }
                // Skip known method-specific/internal names
                if Self::is_non_lexical_name(name) {
                    continue;
                }
                return true;
            }
        }
        false
    }

    /// Every local's interned name, or an empty slice for a hand-built chunk
    /// that never ran `compute_locals_sym`. Only for a caller that treats the
    /// slice as a fast-path subset of a by-name test it still runs.
    // Cost: O(1).
    pub fn locals_syms(&self) -> &[Symbol] {
        if self.locals_sym.len() == self.locals.len() {
            &self.locals_sym
        } else {
            &[]
        }
    }

    /// The interned name of local `idx`. Served from the pre-interned table; a
    /// hand-built chunk that never ran `compute_locals_sym` falls back to
    /// interning on the spot, so a by-Symbol slot match is never silently missed.
    #[inline]
    pub fn local_sym(&self, idx: usize) -> Option<Symbol> {
        match self.locals_sym.get(idx) {
            Some(sym) => Some(*sym),
            None => self.locals.get(idx).map(|n| Symbol::intern(n)),
        }
    }

    /// Pre-intern all local names as Symbols.
    /// The interned `__mutsu_sigilless_alias::<name>` env key of local `idx`.
    /// Served from the pre-interned table; a hand-built chunk that never ran
    /// `compute_locals_sym` falls back to interning it on the spot, so the probe
    /// is never silently skipped.
    #[inline]
    fn local_slot_index(&self) -> &LocalSlotIndex {
        self.local_slot_index.get_or_init(|| {
            let mut index = LocalSlotIndex::default();
            for (idx, name) in self.locals.iter().enumerate() {
                let slot = idx as u32;
                if let Some(sym) = self.local_sym(idx) {
                    index.by_sym.entry(sym).or_default().push(slot);
                }
                let bare = name.strip_prefix(['$', '@', '%', '&']).unwrap_or(name);
                index
                    .by_bare
                    .entry(bare.to_string())
                    .or_default()
                    .push(slot);
                if !is_plain_user_var_name(name) {
                    index.non_plain.push(slot);
                }
                if name == "/" || (!name.is_empty() && name.bytes().all(|b| b.is_ascii_digit())) {
                    index.match_names.push(slot);
                }
                if let Some(alias) = self.alias_sym(idx) {
                    index.by_alias.entry(alias).or_default().push(slot);
                }
            }
            index.sole_slot_by_const = self
                .const_syms
                .iter()
                .map(|sym| match sym.and_then(|sym| index.by_sym.get(&sym)) {
                    Some(slots) if slots.len() == 1 => slots[0],
                    _ => u32::MAX,
                })
                .collect();
            for (_, key) in &self.state_locals {
                let key = key.resolve();
                let Some((head, _ip)) = key.rsplit_once('@') else {
                    continue;
                };
                for (pos, _) in head.match_indices("::") {
                    index.state_names.insert(head[pos + 2..].to_string());
                }
            }
            for (slot, qualified) in &self.our_locals {
                index
                    .our_slots
                    .entry(qualified.clone())
                    .or_default()
                    .push(*slot);
            }
            let self_sym = crate::symbol::wk::self_();
            index.self_slot = [self_sym, crate::term_names::term_key_sym(self_sym)]
                .iter()
                .find_map(|sym| index.by_sym.get(sym)?.first().copied());
            index.any_readonly_term =
                (0..self.locals.len()).any(|idx| self.readonly_term_slot(idx));
            index
        })
    }

    /// Whether `sym` names exactly one local slot and that slot is a
    /// [`Self::readonly_term_slot`] (ADR-17376). A chunk with no readonly term
    /// at all answers without probing the name, which every whole-variable
    /// assignment's readonly check asks.
    // Cost: O(1) amortized (no probe for a chunk without readonly terms, else
    // one hash probe).
    #[inline]
    pub fn names_readonly_term(&self, sym: Symbol) -> bool {
        let index = self.local_slot_index();
        let named = index.any_readonly_term
            && matches!(
                index.by_sym.get(&sym).map(Vec::as_slice),
                Some([slot]) if self.readonly_term_slot(*slot as usize)
            );
        debug_assert_eq!(
            named,
            matches!(self.local_slots_of(sym), [slot] if self.readonly_term_slot(*slot as usize)),
            "LocalSlotIndex::any_readonly_term is stale: a readonly term slot was flagged \
             after the index was built"
        );
        named
    }

    /// Every local slot named `sym`, in slot order (a name can own several
    /// slots: shadow slots for block-scoped redeclarations).
    // Cost: O(1) amortized (one hash probe; the O(L) index is built on first use).
    /// The one local slot the string constant `name_idx` names, or `None`
    /// when it names none or several: [`Self::local_slots_of`] of
    /// [`Self::const_sym`], answered by an index load instead of a hash
    /// probe. Every whole-variable assignment's readonly check asks once a
    /// readonly binding cell exists anywhere, which a loaded `Test` makes
    /// true for the rest of the run (#7565).
    // Cost: O(1) (one indexed load; the index is built on first use).
    #[inline]
    pub fn sole_local_slot_of_const(&self, name_idx: u32) -> Option<u32> {
        match self
            .local_slot_index()
            .sole_slot_by_const
            .get(name_idx as usize)
        {
            Some(&u32::MAX) => None,
            Some(&slot) => Some(slot),
            // A constant appended after the index was built.
            None => match self.local_slots_of(self.const_sym(name_idx)) {
                [slot] => Some(*slot),
                _ => None,
            },
        }
    }

    pub fn local_slots_of(&self, sym: Symbol) -> &[u32] {
        self.local_slot_index()
            .by_sym
            .get(&sym)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    /// The slot of the `self` parameter, else of the term `self` that a method
    /// naming its invocant binds (`compile_shared::body_with_self`).
    // Cost: O(1) amortized (the O(L) index is built on first use).
    pub fn self_slot(&self) -> Option<u32> {
        self.local_slot_index().self_slot
    }

    /// Every local slot whose `:=` alias env key is `alias`, in slot order.
    // Cost: O(1) amortized (one hash probe; the O(L) index is built on first use).
    pub fn alias_slots_of(&self, alias: Symbol) -> &[u32] {
        self.local_slot_index()
            .by_alias
            .get(&alias)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    /// Every `:=` alias env key some local slot carries, with those slots
    /// (in slot order), and how many keys there are.
    // Cost: O(1) amortized to obtain (the O(L) index is built on first use);
    // iterating is O(A), A = alias keys of this chunk's slots.
    pub fn alias_slot_groups(&self) -> (usize, impl Iterator<Item = (Symbol, &[u32])>) {
        let by_alias = &self.local_slot_index().by_alias;
        (
            by_alias.len(),
            by_alias.iter().map(|(k, v)| (*k, v.as_slice())),
        )
    }

    /// Every local slot named `name`, in slot order -- [`Self::local_slots_of`]
    /// for a name that is not interned yet.
    // Cost: O(1) amortized (one hash probe; the O(L) index is built on first use).
    pub fn local_slots_named(&self, name: &str) -> &[u32] {
        // `lookup`, not `intern`: every local name is already interned (the
        // index is keyed by it), so a name that was never interned is not a
        // local, and a hot by-name probe must not pay an intern per call. A
        // hand-built chunk with no pre-interned `locals_sym` interns its names
        // only when the index is built, so it takes the interning path.
        let sym = match Symbol::lookup(name) {
            Some(sym) => sym,
            None if self.locals_sym.len() == self.locals.len() => return &[],
            None => Symbol::intern(name),
        };
        self.local_slots_of(sym)
    }

    /// Every local slot whose name, with one leading sigil stripped, is `bare`.
    // Cost: O(1) amortized (one hash probe; the O(L) index is built on first use).
    pub fn local_slots_of_bare(&self, bare: &str) -> &[u32] {
        self.local_slot_index()
            .by_bare
            .get(bare)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    /// Whether `name` is declared `state` somewhere in this chunk (some
    /// `state_locals` key is `__state_<pkg>::<name>@<ip>`).
    // Cost: O(1) amortized (one hash probe; the index is built on first use).
    pub fn is_state_name(&self, name: &str) -> bool {
        self.local_slot_index().state_names.contains(name)
    }

    /// The `our`-linked local slots aliasing the package variable `qualified`,
    /// in `our_locals` order.
    // Cost: O(1) amortized (one hash probe; the index is built on first use).
    pub fn our_slots_of(&self, qualified: &str) -> &[usize] {
        self.local_slot_index()
            .our_slots
            .get(qualified)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }

    /// The local slots whose name is not a plain user variable (see
    /// [`is_plain_user_var_name`]).
    // Cost: O(1) amortized (the O(L) index is built on first use).
    pub fn non_plain_local_slots(&self) -> &[u32] {
        &self.local_slot_index().non_plain
    }

    /// The local slots named after a match variable -- `$/` (`/`) or a
    /// numbered capture (`0`, `1`, ...) -- in slot order.
    // Cost: O(1) amortized (the O(L) index is built on first use).
    pub fn match_name_local_slots(&self) -> &[u32] {
        &self.local_slot_index().match_names
    }

    pub fn alias_sym(&self, idx: usize) -> Option<Symbol> {
        match self.binding_descs.get(idx).and_then(|d| d.alias_sym) {
            Some(sym) => Some(sym),
            None => self
                .locals
                .get(idx)
                .map(|n| crate::meta_ns::MetaNs::SigillessAlias.key_for_str(n)),
        }
    }

    /// The interned `__mutsu_sigilless_readonly::<name>` env key of local `idx`.
    /// See [`CompiledCode::alias_sym`].
    pub fn readonly_sym(&self, idx: usize) -> Option<Symbol> {
        match self.binding_descs.get(idx).and_then(|d| d.readonly_sym) {
            Some(sym) => Some(sym),
            None => self
                .locals
                .get(idx)
                .map(|n| crate::meta_ns::MetaNs::SigillessReadonly.key_for_str(n)),
        }
    }

    /// True if `local[idx]` is a *plain lexical* name. Was
    /// `plain_locals[idx]`; see [`crate::binding_desc::BindingFlags::plain_local`].
    #[inline]
    /// Whether slot `idx` holds a plain user `@`/`%` lexical (no twigil, no
    /// qualifier): the container counterpart of [`Self::is_plain_local`].
    // Cost: O(|name|).
    pub fn is_plain_container_local(&self, idx: usize) -> bool {
        self.locals.get(idx).is_some_and(|name| {
            name.starts_with(['@', '%']) && crate::env::is_plain_user_lexical(name)
        })
    }

    pub fn is_plain_local(&self, idx: usize) -> bool {
        self.binding_descs
            .get(idx)
            .is_some_and(|d| d.flags.plain_local())
    }

    /// What this slot's declarations settle about its type constraint —
    /// consulted by `native_typed_store_is_identity` (the `SetLocal` fast
    /// path) and `wrap_native_int_arithmetic_result_for_slot` (`++`/`--`). A
    /// slot with no descriptor (a hand-built chunk) reads `Unrecorded`, i.e.
    /// "ask the env", which is what every slot did before this existed.
    #[inline]
    pub fn declared_constraint(&self, idx: usize) -> crate::binding_desc::DeclaredConstraint {
        self.binding_descs
            .get(idx)
            .map_or(crate::binding_desc::DeclaredConstraint::Unrecorded, |d| {
                d.declared_constraint
            })
    }

    /// Whether slot `idx` is this chunk's readonly sigilless term: every
    /// declaration of it is `my \k = EXPR` with a non-variable `EXPR`
    /// (`BindingFlags::readonly_term`), so it is bound to a value and readonly
    /// for its whole life (ADR-17376). Readers of the slot answer from this
    /// whether or not an env marker was written.
    // Cost: O(1).
    #[inline]
    pub fn readonly_term_slot(&self, idx: usize) -> bool {
        self.binding_descs
            .get(idx)
            .is_some_and(|d| d.flags.readonly_term())
            && !self.dup_named_locals.get(idx).copied().unwrap_or(true)
    }

    /// Whether slot `idx` is a [`Self::readonly_term_slot`] that only this
    /// chunk's own ops can name: no closure, by-name or reflective read
    /// reaches it (`needs_env_sync`, `needs_reflective_capture`, a by-name
    /// `stmt_pool` body -- folded into the flags by `compute_needs_env_sync`).
    /// Such a term keeps no `__mutsu_sigilless_readonly::` marker and no env
    /// mirror: `SetTermMark` skips it and its declaration only writes the slot
    /// (ADR-17376).
    // Cost: O(1).
    #[inline]
    pub fn lean_readonly_term_slot(&self, idx: usize) -> bool {
        // Not the program-wide `NON_EVAL_REFLECTIVE_SEEN` latch: a symbolic
        // lookup (`::('Name')`) anywhere in the program would otherwise turn
        // this off everywhere, and the lookups that can name this slot are this
        // chunk's own or a nested closure's (`needs_reflective_capture`). A
        // `CALLER::` reader reaches the slot's value through the calling-frame
        // flush, as for any slot-only local.
        self.readonly_term_slot(idx)
            && !self.needs_env_sync.get(idx).copied().unwrap_or(true)
            && !self.needs_reflective_capture
    }

    /// Whether slot `idx`, holding a sigilless parameter, is one only this
    /// chunk's own ops can name, by the test of
    /// [`Self::lean_readonly_term_slot`]: no closure captures it, no by-name or
    /// reflective lookup and no stashed by-name body reaches it, and no other
    /// declaration shares its name. A positional-light call keeps such a
    /// parameter's readonly verdict in the light frame's own record instead of
    /// an env marker (#19455).
    // Cost: O(1).
    #[inline]
    pub fn lean_sigilless_param_slot(&self, idx: usize) -> bool {
        self.binding_descs
            .get(idx)
            .is_some_and(|d| !d.flags.named_by_stashed_body())
            && !self.dup_named_locals.get(idx).copied().unwrap_or(true)
            && !self.needs_env_sync.get(idx).copied().unwrap_or(true)
            && !self.needs_reflective_capture
    }

    /// Whether slot `idx` is a sigilless term bound to a subscript's or a
    /// call's result ([`BindingFlags::bound_expr_term`](crate::binding_desc::BindingFlags::bound_expr_term))
    /// that only this chunk's own ops can name, by the same test as
    /// [`Self::lean_readonly_term_slot`]. Its readonly state is read off the
    /// slot: a plain value is readonly, a container is written through; no
    /// `__mutsu_sigilless_readonly::` marker is written for it (ADR-17376).
    // Cost: O(1).
    #[inline]
    pub fn lean_bound_term_slot(&self, idx: usize) -> bool {
        self.binding_descs
            .get(idx)
            .is_some_and(|d| d.flags.bound_expr_term())
            && !self.dup_named_locals.get(idx).copied().unwrap_or(true)
            && !self.needs_env_sync.get(idx).copied().unwrap_or(true)
            && !self.needs_reflective_capture
    }

    /// The constant-pool index of slot `idx`'s baked constraint text — see
    /// [`crate::binding_desc::BindingDesc::local_constraint`]. `None` in a
    /// chunk that looks lexicals up by a run-time name (`EVAL`, `::('$x')`,
    /// a pseudo-package), which can redeclare or rebind the slot's variable
    /// behind the bake.
    // Cost: O(1).
    #[inline]
    pub fn local_constraint(&self, idx: usize) -> Option<u32> {
        if self.static_name_lookup || self.needs_reflective_capture {
            return None;
        }
        self.binding_descs.get(idx)?.local_constraint
    }

    /// Whether this chunk declares slot `idx`'s variable itself — see
    /// [`crate::binding_desc::BindingDesc::declared_here`]. `false` for a slot
    /// with no descriptor (a hand-built chunk).
    #[inline]
    pub fn declares_slot(&self, idx: usize) -> bool {
        self.binding_descs.get(idx).is_some_and(|d| d.declared_here)
    }

    /// Whether a frame entry leaves slot `idx` alone instead of seeding it
    /// from the env by name — see
    /// [`crate::binding_desc::BindingDesc::fresh_local`].
    // Cost: O(1).
    #[inline]
    pub fn is_fresh_local(&self, idx: usize) -> bool {
        self.binding_descs.get(idx).is_some_and(|d| d.fresh_local)
    }

    /// Mark the slots [`crate::binding_desc::BindingDesc::fresh_local`]
    /// describes. Runs after `compute_locals_sym` (which settles
    /// `declared_here`) and `compute_free_vars`.
    // Cost: O(l), l = locals; once per compiled chunk.
    fn compute_fresh_locals(&mut self) {
        // An `@`/`%` slot whose binding a `:=` rebinds after its declaration
        // (here or in a nested closure) can carry a typed container's
        // constraint by name from then on (`runtime_var_bind_meta`): it is not
        // an untyped slot, whatever its declaration said. Slots rebound this
        // way are final only now (`compute_free_vars` folds the closures').
        for &slot in &self.rebound_slots {
            // A `:=` can bind the slot to another variable's container, whose
            // constraint the record then follows (#14702's poison rule).
            if let Some(desc) = self.binding_descs.get_mut(slot as usize) {
                desc.local_constraint = None;
            }
            if let Some(desc) = self.binding_descs.get_mut(slot as usize)
                && !desc.flags.simple_scalar_local()
                && desc.declared_constraint == crate::binding_desc::DeclaredConstraint::Untyped
            {
                desc.declared_constraint = crate::binding_desc::DeclaredConstraint::Unrecorded;
            }
        }
        for (desc, sym) in self.binding_descs.iter_mut().zip(self.locals_sym.iter()) {
            // The "initialize once per declaration site" marker of an
            // expression-position container declaration (`==> my @v`,
            // `(my @a)`, see `compile_expr_var_decl`) belongs to one
            // activation: seeded from the env by name it would carry a
            // recursive caller's marker into the callee, which then skips its
            // own declaration and reads the caller's container (#14498).
            let is_decl_marker = sym.with_str(|n| n.starts_with("__do_decl_init_"));
            // A topicalizer's own slot (`__mutsu_given_topic` /
            // `__mutsu_for_topic`, ADR-19613) and a `with`'s once-evaluated
            // condition temp (`__with_tmp_N`) are compiler temporaries this
            // chunk writes before it reads them, under names no binding in a
            // caller ever has. Seeded by name, every call walked the whole
            // env chain once per such slot to find nothing (#8673:
            // `JSON::Fast`'s `jsonify` has seven). A nested closure that names
            // one keeps the seed, as for a `my` variable.
            let is_compiler_temp = crate::symbol::wk::is_topic_slot_sym(*sym)
                || sym.with_str(crate::with_desugar::is_tmp_name);
            let not_shared = !self.param_locals.contains(sym)
                && !self.free_var_syms.contains(sym)
                && !self.free_var_writes.contains(sym);
            desc.fresh_local = is_decl_marker
                || (is_compiler_temp && not_shared)
                || (desc.declared_here && self.my_declared_sym.contains(sym) && not_shared);
        }
    }

    /// Record that `name`'s declaration constrains it to `tc` — see
    /// [`Self::pending_declared_constraints`]. Called once per `SetVarType*`
    /// the compiler emits.
    pub fn note_declared_constraint(&mut self, name: &str, tc: &str) {
        self.merge_declared_constraint(name, crate::binding_desc::DeclaredConstraint::classify(tc));
    }

    /// Record the constraint text (constant `tc_idx`) a plain-scalar
    /// declaration of `name` spells, for [`crate::binding_desc::BindingDesc::local_constraint`]:
    /// a spelling the compiler did not find `plain` (a builtin type name with
    /// no smiley, coercion or parameterization), or a second declaration
    /// spelling another text, keeps the slot out of the bake (#14702).
    pub fn note_declared_constraint_text(
        &mut self,
        name: &str,
        tc_idx: u32,
        plain: bool,
        hoisted: bool,
    ) {
        use crate::binding_desc::DeclaredConstraintText;
        // The hoisted registration repeats its declaration's own text.
        if hoisted && plain {
            return;
        }
        let entry = self
            .pending_declared_constraints
            .entry(name.to_string())
            .or_default();
        // One declaration per slot. A second one (sibling blocks each
        // declaring `my Int $x`, which share the slot) may run in a scope
        // whose record the slot's readers do not see, and a store between
        // the first scope's exit and the second declaration finds no
        // constraint in force: the bake cannot tell those apart.
        entry.text = match (entry.text, plain) {
            (DeclaredConstraintText::None, true) => DeclaredConstraintText::One(tc_idx),
            _ => DeclaredConstraintText::Conflicting,
        };
    }

    /// Record that this chunk declares `name` with no type constraint — see
    /// [`crate::binding_desc::DeclaredConstraint::Untyped`].
    pub fn note_untyped_declaration(&mut self, name: &str) {
        self.merge_declared_constraint(name, crate::binding_desc::DeclaredConstraint::Untyped);
    }

    /// Record that this chunk declares `name` without settling its
    /// constraint for the store fast path (a typed parameter, an `@`/`%`
    /// variable): only [`crate::binding_desc::BindingDesc::declared_here`]
    /// follows from it.
    pub fn note_declared_local(&mut self, name: &str) {
        self.merge_declared_constraint(name, crate::binding_desc::DeclaredConstraint::Declared);
    }

    /// Record that `name` is out of the bake's reach — a trait was applied to
    /// it, and `ApplyVarTrait`'s container/class branches rewrite the
    /// constraint at run time (`vm_var_trait_ops`), which no compile-time
    /// record can describe.
    pub fn poison_declared_constraint(&mut self, name: &str) {
        self.merge_declared_constraint(name, crate::binding_desc::DeclaredConstraint::Conflicting);
    }

    fn merge_declared_constraint(
        &mut self,
        name: &str,
        incoming: crate::binding_desc::DeclaredConstraint,
    ) {
        if let Some(cur) = self.pending_declared_constraints.get_mut(name) {
            cur.constraint.merge(incoming);
        } else {
            self.pending_declared_constraints.insert(
                name.to_string(),
                crate::binding_desc::PendingDeclaredConstraint {
                    constraint: incoming,
                    ..Default::default()
                },
            );
        }
    }

    /// The descriptor of `local[idx]` if a store into it may take the
    /// plain-scalar fast path, else `None`. Was `simple_scalar_locals[idx]`;
    /// see [`crate::binding_desc::BindingFlags::simple_scalar_local`]. It
    /// returns the descriptor so the fast path's later per-slot checks do not
    /// look it up again.
    #[inline]
    pub fn simple_scalar_local_desc(
        &self,
        idx: usize,
    ) -> Option<&crate::binding_desc::BindingDesc> {
        self.binding_descs
            .get(idx)
            .filter(|d| d.flags.simple_scalar_local())
    }

    /// A `for ... -> $h` whose parameter had no slot when the loop was compiled
    /// (the same name is declared by a later statement of the unit, so the
    /// body's reads and stores were compiled by name) still finds that later
    /// slot at run time, where by-name lookups prefer the slot. Name it as the
    /// loop's `param_local`, so the loop keeps the slot in step with the
    /// parameter it binds each iteration and puts it back afterwards, as it
    /// does for a slot that existed before the loop.
    // Cost: O(f * l) for f for-loops of the chunk and l locals; run once at finalize.
    fn bind_for_params_to_later_locals(&mut self) {
        let mut patches: Vec<(usize, u32)> = Vec::new();
        for (pos, op) in self.ops.iter().enumerate() {
            let OpCode::ForLoop(spec) = op else { continue };
            let Some(idx) = spec.param_idx else { continue };
            if spec.param_local.is_some() {
                continue;
            }
            let Some(ValueView::Str(name)) = self.constants.get(idx as usize).map(Value::view)
            else {
                continue;
            };
            if name.starts_with(['@', '%', '&', '^', '\\']) {
                continue;
            }
            if let Some(slot) = self.locals.iter().position(|l| l.as_str() == name.as_str()) {
                patches.push((pos, slot as u32));
            }
        }
        for (pos, slot) in patches {
            if let OpCode::ForLoop(spec) = &mut self.ops[pos] {
                spec.param_local = Some(slot);
            }
        }
    }

    /// Computes the five per-local metadata `Symbol`s on every
    /// [`crate::binding_desc::BindingDesc`], plus `locals_sym`.
    ///
    /// Deliberately still a bulk finalize-time pass rather than done at
    /// [`crate::compiler::Compiler::alloc_local`] time alongside the
    /// `flags` half of the descriptor: `flags` is a closed-form scan of the
    /// name alone, but moving the five interns here as well would be an
    /// unrelated, unmeasured change to when the `Symbol` table takes them —
    /// out of scope for this consolidation. A hand-built chunk that pushes
    /// straight to `locals` without a matching `binding_descs` entry (several
    /// unit tests do) is padded with defaults before being filled in, which
    /// is why every entry ends up `Some` afterwards regardless of how it
    /// started.
    pub fn compute_locals_sym(&mut self) {
        self.locals_sym = self.locals.iter().map(|s| Symbol::intern(s)).collect();
        self.bind_for_params_to_later_locals();
        if self.binding_descs.len() < self.locals.len() {
            self.binding_descs.resize(
                self.locals.len(),
                crate::binding_desc::BindingDesc::default(),
            );
        }
        // Fold the name-keyed declaration records onto their slots and drop
        // them: compile-time scaffolding, like `const_index` below.
        // Every name in the map is declared by this chunk; only a plain-scalar
        // slot takes the constraint (the store fast path's bake, see
        // `Compiler::emit_set_var_type_op`).
        let pending = std::mem::take(&mut self.pending_declared_constraints);
        if !pending.is_empty() {
            for (desc, name) in self.binding_descs.iter_mut().zip(self.locals.iter()) {
                if let Some(&pd) = pending.get(name.as_str()) {
                    let c = pd.constraint;
                    desc.declared_here = true;
                    if desc.flags.simple_scalar_local() {
                        // Only a slot whose declarations all agree, with no
                        // trait (`Conflicting`) and no untyped declaration
                        // beside the typed ones, takes the text.
                        if let crate::binding_desc::DeclaredConstraintText::One(tc_idx) = pd.text
                            && matches!(
                                c,
                                crate::binding_desc::DeclaredConstraint::NonNative
                                    | crate::binding_desc::DeclaredConstraint::NativeInt
                                    | crate::binding_desc::DeclaredConstraint::NativeUint
                                    | crate::binding_desc::DeclaredConstraint::NativeStr
                                    | crate::binding_desc::DeclaredConstraint::NativeNum
                            )
                        {
                            desc.local_constraint = Some(tc_idx);
                        }
                        desc.declared_constraint = match c {
                            crate::binding_desc::DeclaredConstraint::Declared => {
                                crate::binding_desc::DeclaredConstraint::Unrecorded
                            }
                            other => other,
                        };
                    } else if c == crate::binding_desc::DeclaredConstraint::Untyped {
                        // An `@`/`%` declared without a constraint, in every
                        // declaration of its slot (a typed one would have
                        // folded this to `Conflicting`): a store has none to
                        // check, so it skips the by-name record probe.
                        desc.declared_constraint = c;
                    }
                }
            }
        }
        for (desc, name) in self.binding_descs.iter_mut().zip(self.locals.iter()) {
            desc.alias_sym = Some(crate::meta_ns::MetaNs::SigillessAlias.key_for_str(name));
            desc.readonly_sym = Some(crate::meta_ns::MetaNs::SigillessReadonly.key_for_str(name));
        }
    }

    /// Compute which locals need to be synced to env.
    /// A local needs env sync if it's referenced by GetGlobal/SetGlobal/etc.
    /// in this code. Locals only accessed via GetLocal don't need env sync,
    /// which reduces env size and makes method call env clones cheaper.
    /// The per-slot `state` flags that depend on the result follow it.
    /// The slots a constant Array of Int lists.
    // Cost: O(n), n = the array's length.
    pub fn const_int_list(&self, idx: u32) -> Vec<usize> {
        self.constants
            .get(idx as usize)
            .and_then(Value::as_list_items)
            .map(|items| {
                items
                    .iter()
                    .filter_map(|item| match item.view() {
                        ValueView::Int(slot) => usize::try_from(slot).ok(),
                        _ => None,
                    })
                    .collect()
            })
            .unwrap_or_default()
    }

    pub fn compute_needs_env_sync(&mut self) {
        self.compute_needs_env_sync_body();
        self.compute_state_slot_flags();
    }

    fn compute_needs_env_sync_body(&mut self) {
        // The ip -> line table must stay index-aligned with `ops`: a code path
        // that pushes/removes an op without going through `emit()` (or without
        // mirroring the change into `op_lines`) would shift every later line.
        // A chunk built entirely by hand never calls `emit()`, so an empty table
        // is also valid — `line_at` then reports "no line information".
        debug_assert!(
            self.op_lines.is_empty() || self.op_lines.len() == self.ops.len(),
            "op_lines desynced from ops ({} vs {})",
            self.op_lines.len(),
            self.ops.len()
        );
        // This chunk is finalized: drop the constant-pool dedup index, which is
        // compile-time scaffolding (ADR-0006 §2.4). A constant added afterwards
        // (a runtime-built chunk being patched) simply takes a fresh slot.
        self.const_index = rustc_hash::FxHashMap::default();
        // Does the body touch the topic `$_`? Any read/write of `$_` interns the
        // name `"_"` into the constant pool (GetGlobal/SetGlobal name), so a
        // pool scan is a sound (never-miss) over-approximation — a stray string
        // literal `"_"` only costs a harmless extra topic-shadow write on that
        // routine's calls. A topic-free routine (e.g. `fib`) has no `"_"`
        // constant, so its hot-loop calls skip the shadow write entirely.
        // A block nested in this one that reads `$_` without binding its own
        // reads this one's, so its read counts here too (a nested routine owns
        // its own), as `uses_routine_state` folds in nested blocks.
        // A regex literal that captures the frame's `$_` (`LoadRegexClosure`
        // with a topic) reads it too, although it names no `"_"`: without
        // this, a routine whose body is `/x/` got no topic shadow and its
        // regex captured the caller's `$_`, and a block `{ /a/ }` did not
        // share its creator's topic container (#21463).
        self.reads_topic = self
            .constants
            .iter()
            .any(|c| matches!(c.view(), crate::value::ValueView::Str(s) if s.as_str() == "_"))
            || self
                .ops
                .iter()
                .any(|op| matches!(op, OpCode::LoadRegexClosure { topic: Some(_), .. }))
            || self
                .closure_compiled_codes
                .iter()
                .any(|c| c.reads_topic && !c.is_routine);
        self.mentions_native_scalar_type_name = self.constants.iter().any(|c| {
            matches!(c.view(), crate::value::ValueView::Str(s) if matches!(s.as_str(), "int" | "str" | "num")
                || crate::native_types::is_native_int_type(s.as_str()))
        });
        (self.uses_routine_state, self.sets_routine_state) = self.scan_routine_state();
        self.compute_const_syms();
        self.compute_locals_sym();
        self.force_shadowed_outer_captures();
        self.compute_free_vars();
        self.compute_fresh_locals();
        self.compute_readonly_loop_params();
        // Collect env-only `my` declarations so the method-dispatch return merge
        // can treat them as callee-local and not propagate them into a same-named
        // caller lexical across (self-)recursion. Two sources:
        //  (1) top-level `SetVarDynamic` ops (a `my $x`/`@x`/`%x` with no slot),
        //  (2) `my` declarations inside a *deferred* body stashed in `stmt_pool`
        //      (a `gather`/block/`while` body run by-name against the method env,
        //      e.g. zef `!find-prereq-candidates`'s `my @needed`), which never
        //      reaches the top-level op scan.
        let mut decls: std::collections::HashSet<String> = std::collections::HashSet::new();
        for op in &self.ops {
            if let OpCode::SetVarDynamic { name_idx, .. } = op
                && let Some(crate::value::ValueView::Str(name)) =
                    self.constants.get(*name_idx as usize).map(Value::view)
            {
                decls.insert(name.to_string());
            }
        }
        crate::ast::collect_all_my_decl_names(&self.stmt_pool, &mut decls);
        // Keep only names that are NOT compiled local slots (those are already
        // excluded from the merge via `method_local_keys`/`code.locals`).
        let mut env_only: Vec<String> = decls
            .into_iter()
            .filter(|n| !self.locals.iter().any(|l| l == n))
            .collect();
        // Name order, not the set's per-process hash order (ADR-11756 §2.5).
        env_only.sort_unstable();
        self.env_only_decls = env_only;
        // Always scan for reflective caller-lexical access (independent of the
        // needs_env_sync early returns below), so the global flag is set even for
        // loop/block or zero-local frames.
        self.scan_reflective_name_access();
        // After the scan: it reads `needs_reflective_capture`.
        self.compute_fixed_container_locals();
        // Conservative fallback: code that runs inline control-flow bodies with
        // their own env/locals juggling (for/while/loop bodies, which the
        // loop-phaser desugaring threads state through by name via `env`, e.g.
        // the `__mutsu_loop_first_`/`__mutsu_loop_ran_` control temps) cannot
        // safely treat any local as slot-only -- a slot value may not survive the
        // loop's per-iteration env round-trips. The same applies to the op that
        // stashes a body in the `stmt_pool` and compiles/runs it at runtime
        // against the live env by name -- `MakeGather` (a gather block,
        // vm_register_ops::exec_make_gather_op): the body is not in
        // `closure_compiled_codes`, so the nested-closure free-var scan below
        // cannot see which lexicals it reads. For such a frame `free_var_syms` is
        // incomplete, so this flag drives the whole-env fallback in two places:
        // the dual-store flush blanket here, and the closure upvalue capture
        // (`capture_closure_env`). Computed unconditionally (before the n==0
        // early return) so zero-local closures wrapping a `gather` are covered
        // too. Recursion-heavy code without these (e.g. `fib`) is
        // unaffected and still skips the per-call flush for its slot-only params.
        let n = self.locals.len();
        self.needs_env_sync = vec![false; n];
        // ADR-17376: a stashed body that runs by name can name a readonly
        // term, so the term keeps its env marker and mirror.
        if !self.stmt_pool_only_compiled_closures() {
            for desc in &mut self.binding_descs {
                if desc.flags.readonly_term() {
                    desc.flags.note_other_term_decl();
                }
                desc.flags.note_named_by_stashed_body();
            }
        }
        // A dynamic `&*name` parameter is read by name from callees' frames, so
        // its slot is always mirrored into the env (a `$*name` has no slot).
        for (slot, name) in self.locals.iter().enumerate() {
            if name.starts_with("&*") {
                self.needs_env_sync[slot] = true;
            }
        }
        self.env_consumer_slots = EnvConsumerSlots::default();
        let mut has_for_loop = false;
        let mut has_block_scope = false;
        let mut has_block_local_scope = false;
        let mut has_gather = false;
        let mut has_package_scope = false;
        let mut for_loop_slots = vec![false; n];
        let mut block_scope_slots = vec![false; n];
        let mut block_local_scope_slots = vec![false; n];
        let mut block_local_declared = vec![false; n];
        let mut gather_slots = vec![false; n];
        let mut package_scope_slots = vec![false; n];
        let mut package_scope_lists: Vec<(usize, Vec<u32>)> = Vec::new();
        for (op_idx, op) in self.ops.iter().enumerate() {
            match op {
                OpCode::ForLoop(spec) => {
                    has_for_loop = true;
                    for slot in [
                        spec.param_local,
                        spec.topic_local,
                        spec.source_container_local,
                    ]
                    .into_iter()
                    .flatten()
                    .chain(spec.source_var_locals.iter().flatten().copied())
                    .chain(spec.single_array_source_local)
                    {
                        if let Some(needed) = for_loop_slots.get_mut(slot as usize) {
                            *needed = true;
                        }
                    }
                    self.mark_name_access_slots_with(
                        op_idx + 1,
                        spec.body_end as usize,
                        &mut for_loop_slots,
                        false,
                    );
                }
                OpCode::BlockScope { end, .. } => {
                    has_block_scope = true;
                    self.mark_name_access_slots(op_idx + 1, *end as usize, &mut block_scope_slots);
                    self.mark_local_access_slots(op_idx + 1, *end as usize, &mut block_scope_slots);
                }
                OpCode::BlockLocalScope { body_end, .. } => {
                    has_block_local_scope = true;
                    self.mark_name_access_slots(
                        op_idx + 1,
                        *body_end as usize,
                        &mut block_local_scope_slots,
                    );
                    // Only the branch's own declarations (and, below, their
                    // same-named peers) meet the exit restore by name; an
                    // enclosing local the branch merely reads or writes
                    // through its slot is never reconciled from the env.
                    // A declaration whose name no other slot carries is
                    // filtered out below (`block_local_declared`).
                    self.mark_declared_slots(
                        op_idx + 1,
                        *body_end as usize,
                        &mut block_local_declared,
                    );
                    // A declaration with no slot of its own (an env-only `my`)
                    // that names a slot shadows it by name: that slot is
                    // restored by name at the exit, whoever else shares it.
                    self.mark_slots_named_by_slotless_decls(
                        op_idx + 1,
                        *body_end as usize,
                        &mut block_local_scope_slots,
                    );
                }
                OpCode::MakeGather(_, Some(cc_idx), _) => {
                    has_gather = true;
                    self.mark_closure_parent_slots(*cc_idx, &mut gather_slots);
                }
                OpCode::MakeGather(_, None, _) => has_gather = true,
                OpCode::PackageScope {
                    body_end,
                    own_slots_idx,
                    ..
                } => {
                    has_package_scope = true;
                    let mut body_slots = vec![false; n];
                    self.mark_name_access_slots(op_idx + 1, *body_end as usize, &mut body_slots);
                    self.mark_local_access_slots(op_idx + 1, *body_end as usize, &mut body_slots);
                    self.mark_package_body_own_slots(*own_slots_idx, &mut body_slots);
                    self.mark_same_named_slot_peers(&mut body_slots);
                    let list: Vec<u32> = body_slots
                        .iter()
                        .enumerate()
                        .filter_map(|(slot, &touched)| touched.then_some(slot as u32))
                        .collect();
                    for &slot in &list {
                        package_scope_slots[slot as usize] = true;
                    }
                    package_scope_lists.push((op_idx, list));
                }
                _ => {}
            }
        }
        // A block declaration's entry prelude may clear the previously visible
        // same-named outer slot. Block exit restores that exact peer from env,
        // so every simultaneously live peer is a dependency of this consumer —
        // still a precise duplicate-name subset, never a frame-wide blanket.
        if has_block_scope {
            self.mark_same_named_slot_peers(&mut block_scope_slots);
        }
        if has_block_local_scope {
            // A branch's declaration is restored by name at the branch's exit
            // only when its name is shared: the general declaration records it
            // in `block_declared_vars`, and the exit takes the name back or
            // restores the shadowed outer binding. A slot that is the only one
            // with its name needs none of that. Its declaration takes the
            // env-free lane (`env_free_decl_slot`), which resets the slot on
            // every entry, and nothing outside the branch reaches the slot: a
            // by-name reader is marked above (`mark_name_access_slots`) and a
            // closure capture gives the slot a cell. Marking such a slot made
            // every `my` inside an `if` branch keep an env mirror, write it on
            // each declaration and remove it on each exit (#18274).
            let mut slots_per_name: std::collections::HashMap<&str, u32> =
                std::collections::HashMap::with_capacity(n);
            for name in &self.locals {
                *slots_per_name.entry(name.as_str()).or_insert(0) += 1;
            }
            for (slot, declared) in block_local_declared.iter().copied().enumerate() {
                if declared && slots_per_name.get(self.locals[slot].as_str()).copied() > Some(1) {
                    block_local_scope_slots[slot] = true;
                }
            }
            self.mark_same_named_slot_peers(&mut block_local_scope_slots);
        }
        // `exec_package_scope_op` restores the SAME "every simultaneously live
        // peer" way `BlockScope`/`BlockLocalScope` do (its `restored_env`
        // reconciliation reads/writes bare env keys, not slot indices, so a
        // same-named peer slot is indistinguishable from the one actually
        // referenced in the body).
        if has_package_scope {
            self.mark_same_named_slot_peers(&mut package_scope_slots);
        }
        if has_for_loop {
            self.env_consumer_slots.for_loop = for_loop_slots;
        }
        if has_block_scope {
            self.env_consumer_slots.block_scope = block_scope_slots;
        }
        if has_block_local_scope {
            self.env_consumer_slots.block_local_scope = block_local_scope_slots;
        }
        if has_gather {
            self.env_consumer_slots.gather_list = gather_slots
                .iter()
                .enumerate()
                .filter_map(|(i, &g)| g.then_some(i as u32))
                .collect();
            self.env_consumer_slots.gather = gather_slots;
        }
        if has_package_scope {
            self.env_consumer_slots.package_scope = package_scope_slots;
            for (list_idx, (op_idx, list)) in package_scope_lists.into_iter().enumerate() {
                if let OpCode::PackageScope { slots_idx, .. } = &mut self.ops[op_idx] {
                    *slots_idx = list_idx as u32;
                }
                self.env_consumer_slots.package_scope_lists.push(list);
            }
        }
        // §1.4 shadow slots: flag every slot whose name occupies more than one
        // `locals` slot (a genuine inner-block shadow under MUTSU_SHADOW_SLOTS)
        // so the whole-locals env broadcasts skip them — see `dup_named_locals`.
        // Computed before the early returns below so it is populated for
        // BlockScope-carrying frames too (the very frames that shadow).
        self.dup_named_locals = vec![false; n];
        {
            let mut first_seen: std::collections::HashMap<&str, usize> =
                std::collections::HashMap::with_capacity(n);
            let mut dups: Vec<usize> = Vec::new();
            for (i, name) in self.locals.iter().enumerate() {
                match first_seen.get(name.as_str()) {
                    Some(&first) => {
                        dups.push(first);
                        dups.push(i);
                    }
                    None => {
                        first_seen.insert(name.as_str(), i);
                    }
                }
            }
            self.has_dup_named_locals = !dups.is_empty();
            for i in dups {
                self.dup_named_locals[i] = true;
            }
        }
        // ForLoop's iteration-local restore still journals shadowed bindings by
        // name. Publish only the duplicate-name slots that can participate in
        // that journal; ordinary loop slots are already covered by the baked
        // source/body bitmap above.
        if has_for_loop {
            for (slot, is_duplicate) in self.dup_named_locals.iter().copied().enumerate() {
                if is_duplicate {
                    self.env_consumer_slots.for_loop[slot] = true;
                }
            }
        }
        if n == 0 {
            return;
        }
        let locals_map: std::collections::HashMap<&str, usize> = self
            .locals
            .iter()
            .enumerate()
            .map(|(i, name)| (name.as_str(), i))
            .collect();
        // Single-store Slice E Part 2: a nested closure no longer reads its free
        // variables from this frame's flushed env — `capture_closure_env` reads
        // this frame's own locals straight from the slot store (the live upvalue).
        // So a local being a closure free variable no longer forces an env flush
        // here. (Mutation propagation back to the parent still flows through the
        // reverse env_dirty path, and a captured-and-mutated local is boxed into a
        // shared `ContainerRef` cell by `box_captured_lexicals`, so the closure and
        // parent share one cell.) Only a local genuinely read/written *by name* in
        // this frame (below) still needs the slot mirrored into env.
        for (op_idx, op) in self.ops.iter().enumerate() {
            let name_idx = match op {
                OpCode::GetGlobal(idx, _)
                | OpCode::GetLexFree { name_idx: idx, .. }
                | OpCode::GetLexFreeDeferred { name_idx: idx, .. }
                | OpCode::BindLocalScalar {
                    lex_free: true,
                    name_idx: idx,
                    ..
                }
                | OpCode::GetGlobalDeferred(idx, _)
                | OpCode::SetGlobal(idx, _)
                | OpCode::SetUpvalue { name_idx: idx, .. }
                | OpCode::SetGlobalRaw { name_idx: idx, .. }
                // A `++`/`--` that carries its slot reads and writes that
                // slot (`exec_scalar_incdec_op`); only a slotless one resolves
                // the variable by name.
                | OpCode::PostIncrement(idx, None)
                | OpCode::PostDecrement(idx, None)
                | OpCode::PreIncrement(idx, None)
                | OpCode::PreDecrement(idx, None)
                | OpCode::GetArrayVar(idx)
                | OpCode::GetHashVar(idx)
                | OpCode::AssignExpr(idx, _)
                | OpCode::TopicDotAssign(idx)
                | OpCode::IndexAssignExprNested { name_idx: idx, .. }
                | OpCode::IndexAssignDeepNested { name_idx: idx, .. }
                | OpCode::MultiDimIndexAssignNested { name_idx: idx, .. }
                | OpCode::MultiDimIndexAssign { name_idx: idx, .. } => Some(*idx),
                OpCode::AtomicCompoundVar { name_idx, .. } => Some(*name_idx),
                // The tag names the container a topic/element alias writes back to
                // (`with %h<k> { } else { $_ = v }`, `given @a.reverse`): the
                // write-back resolves it by name.
                OpCode::TagElementSource { container_idx, .. }
                | OpCode::TagElementSourcePath { container_idx, .. } => Some(*container_idx),
                // A sigilless term's tag that carries its slot and feeds the
                // `given`/`with` right after it is resolved through that slot
                // (`given_topic_alias_cell`), so it reads nothing by name.
                OpCode::TagContainerRef(_, Some(_))
                    if self.slotted_sigilless_given_tag(op_idx) =>
                {
                    None
                }
                OpCode::TagContainerRef(idx, _) | OpCode::TagContainerRefReversed(idx, _) => {
                    Some(*idx)
                }
                // An aggregate (or sigilless alias) argument: the callee may bind its
                // parameter to the caller's variable by name and write it back
                // there (`sub f(\c) { c<b> = 1 }`, `is rw`).
                OpCode::WrapVarRef { name_idx, .. }
                    if matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(name)) if name.starts_with(['@', '%'])
                    ) =>
                {
                    Some(*name_idx)
                }
                _ => None,
            };
            if let Some(idx) = name_idx
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
                && let Some(&slot) = locals_map.get(name.as_str())
            {
                self.needs_env_sync[slot] = true;
            }
            // The source variables of an element `:=` (`@d[0] := $n`,
            // `%d.BIND-KEY(k, $n)`): the store shares the source's container
            // by looking its name up in the env (`bind_key_source_cell`, the
            // `promote_bind_source_cell` sites), and promotes a fresh cell when
            // the env holds none. A source whose slot alone holds its cell
            // (`my $n := @a[$i]` seated env-free) was promoted away from that
            // cell, detaching `$n` from `@a[$i]` (#22443).
            for name in self.element_bind_source_names(op_idx, op) {
                if let Some(&slot) = locals_map.get(name.as_str()) {
                    self.needs_env_sync[slot] = true;
                }
            }
            // An op that resolves a `@`/`%` container by name to store into it
            // or call a method on it (`@x.push`, `%h{$k} = v`, `@a[$i]++`)
            // reads that name from env (#12526). Only aggregates: a scalar
            // `$x.method` target is read from its slot.
            let container_idx = match op {
                OpCode::CallMethodMut {
                    target_name_idx, ..
                } => Some(*target_name_idx),
                _ => self.op_container_mutate_const_idx(op),
            };
            // A scalar target of a push-family method vivifies by name when it
            // holds a type object (`sub f($p is rw) { $p.push(1) }`): the new
            // container is written back through the env binding.
            let scalar_vivifies = matches!(
                op,
                OpCode::CallMethodMut { name_idx, .. }
                    if matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(method)) if Self::is_mutating_container_method(&method)
                    )
            );
            if let Some(idx) = container_idx
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
                && (name.starts_with(['@', '%']) || scalar_vivifies)
                && let Some(&slot) = locals_map.get(name.as_str())
            {
                self.needs_env_sync[slot] = true;
            }
        }
        // A variable's name pushed as a string VALUE (`__mutsu_cas_array_multidim
        // ("@p", @p, ..)`, `__mutsu_*_var("$x", ..)`): the callee resolves and
        // republishes the variable by that name, so its env mirror must stay
        // current whichever builtin it is. A plain string literal that happens to
        // spell a local only costs that local its slot-only status -- so only in
        // a chunk that calls such a builtin at all: they are all `__mutsu_*`
        // helpers the compiler or parser emits, and a routine that has none
        // (`@flags.push('overspent')` next to a `my Int $overspent`) has no
        // consumer for the name.
        let calls_internal_helper = self.ops.iter().any(|op| {
            Self::op_callee_name_const_idx(op).is_some_and(|idx| {
                matches!(
                    self.constants.get(idx as usize).map(Value::view),
                    Some(ValueView::Str(name)) if name.starts_with("__mutsu_")
                )
            })
        });
        for op in self.ops.iter().filter(|_| calls_internal_helper) {
            if let OpCode::LoadConst(idx) = op
                && let Some(ValueView::Str(name)) =
                    self.constants.get(*idx as usize).map(Value::view)
                && let Some(&slot) = locals_map.get(name.as_str())
            {
                self.needs_env_sync[slot] = true;
            }
        }
        // A split package body writes its variables back to the package's store
        // from the env. Another package of the unit may declare the name too:
        // the lookups by name above found the last slot of it only (#23622).
        let mut seeded = vec![false; n];
        for op in &self.ops {
            if let OpCode::SeedPackageBodySlots { slots_idx } = op {
                for slot in self.const_int_list(*slots_idx) {
                    seeded[slot] = true;
                }
            }
        }
        if seeded.contains(&true) {
            self.mark_same_named_slot_peers(&mut seeded);
            for (slot, _) in seeded.iter().enumerate().filter(|(_, seeded)| **seeded) {
                self.needs_env_sync[slot] = true;
            }
        }
        // `our $x` binds the bare name in the env to the package variable's
        // cell, and the exit of its scope gives the name back to the variable
        // it shadowed from there: an enclosing `my $x` needs its mirror
        // (#23620). Not another `our` slot of the name (two packages with an
        // `our $x` each): it would overwrite that mirror with its own value.
        for (slot, _) in &self.our_locals {
            let Some(name) = self.locals.get(*slot) else {
                continue;
            };
            for (peer, other) in self.locals.iter().enumerate() {
                if other == name && !self.our_locals.iter().any(|(s, _)| *s == peer) {
                    self.needs_env_sync[peer] = true;
                }
            }
        }
        // A regex match writes `$/` by name, so a `$/` that is a local or a
        // parameter lives in the env as well as its slot.
        if let Some(&slot) = locals_map.get("/") {
            self.needs_env_sync[slot] = true;
        }
        // `(B)` per-store env-write gate — closure-capture cluster fold.
        // A nested closure normally reads its free variables straight from this
        // frame's live slot store (`capture_closure_env`), so a closure-captured
        // local does NOT force an env flush in the default build (the J4d env
        // decoupling). But when such a closure is handed to a by-name slow-path
        // consumer — the `.map`/`.grep` fast loop, for instance, pre-inserts the
        // closure's captured env into `self.env` only for keys ABSENT there, so it
        // reads a captured free var back from THIS frame's env by name — the env
        // mirror must be current. Under the (B) per-store env-write a plain
        // lexical's store skips that mirror, leaving the decl-seed `Any`, so the
        // consumer reads a stale value. Fold every nested-closure free var that is
        // one of this frame's own locals back into `needs_env_sync` so its store
        // keeps mirroring. It never touches a hot-arithmetic loop local (those are
        // not closure free variables).
        {
            // Atomic-op targets (`⚛$x`, `$x ⚛= v`, `cas($x, …)`) resolve their
            // variable by NAME from env in the `__mutsu_*_var` builtin. Keep the
            // mirror current so a non-`atomicint` scalar is not read as its
            // decl-seed placeholder under the gate. (Recorded at emit time in
            // `atomic_env_sync_locals`; an `atomicint` reads the shared store
            // first, so folding it here is harmless.)
            for &slot in &self.atomic_env_sync_locals {
                if let Some(b) = self.needs_env_sync.get_mut(slot as usize) {
                    *b = true;
                }
            }
            // A local that reaches an rw-arg-sink builtin (`cas` et al.) inside
            // a nested closure at ANY depth — `rw_arg_env_sync_syms`, already
            // bubbled transitively up to the owning frame by
            // `compute_free_vars` — needs the same treatment: the builtin
            // resolves and reconciles it by NAME, so its env/cross-thread
            // mirror must stay live even though it is otherwise unread by
            // name in this frame.
            for sym in &self.rw_arg_env_sync_syms {
                if let Some(&slot) = sym.with_str(|s| locals_map.get(s))
                    && let Some(b) = self.needs_env_sync.get_mut(slot)
                {
                    *b = true;
                }
            }
            // A bare call whose callee name collides with one of this frame's own
            // declared lexicals (`my $e; e()` — `$e` is stored under the bare name
            // `e`) reaches the function-call fallback, which reads `env[e]` to decide
            // whether the call is a bound-generic-type-parameter coercion
            // (`T()` -> `Int(Any)`). Under the gate a plain `my $e` keeps only its
            // decl-seed `Any` in env (its initializing store's mirror is skipped), so
            // the fallback sees `Package(Any)` and resolves `e()` to `Any(Any)`
            // instead of dying with X::Undeclared (roast S32-trig/e.t). Fold every
            // such colliding local back into `needs_env_sync` so its env mirror stays
            // live and the fallback reads the real value. Gate-ON only, so the
            // default build is byte-identical / perf-neutral.
            for op in &self.ops {
                if let Some(idx) = Self::op_callee_name_const_idx(op)
                    && let Some(ValueView::Str(name)) =
                        self.constants.get(idx as usize).map(Value::view)
                    && let Some(&slot) = locals_map.get(name.as_str())
                {
                    self.needs_env_sync[slot] = true;
                }
            }
            for nested in &self.closure_compiled_codes {
                for sym in &nested.free_var_syms {
                    let slot = sym.with_str(|s| {
                        locals_map.get(s).copied().or_else(|| {
                            // A `@$x` / `%$x` deref of a scalar records its free var
                            // as `@x` / `%x` (the array/hash-context spelling), but the
                            // underlying lexical is the sigil-less scalar `x`. Fall back
                            // to the stripped name so the deref keeps `x`'s env mirror
                            // live — the closure's `GetArrayVar`/`GetHashVar` reads it
                            // by name (roast S32-list/skip.t: `throws-like { @$s }` must
                            // see the consumed Seq bound to `$s`).
                            s.strip_prefix(['@', '%', '&'])
                                .and_then(|bare| locals_map.get(bare).copied())
                        })
                    });
                    if let Some(slot) = slot {
                        self.needs_env_sync[slot] = true;
                    }
                }
                // A nested closure whose ONLY use of an outer SCALAR is an
                // in-place container mutation (`$bh<a>:delete`, `$h<k> = v`,
                // `$a[i]++`) never records that scalar in `free_var_syms`: those
                // ops are classified as container mutations, and the
                // container-write free-var set is filtered to `@`/`%` aggregates
                // (a scalar holding a Bag/Hash/Array is neither). Under the gate
                // the outer `my $bh = <a a b>.BagHash` skips its env mirror, so
                // when the closure runs by-name in a carrier (`lives-ok { … }`)
                // its `:delete` reads the decl-seed `Any` from env and the
                // mutation vanishes. Fold such scalars into `needs_env_sync` too,
                // so the outer store keeps mirroring the live container. Gate-ON
                // only, so the default build is byte-identical / perf-neutral.
                for op in &nested.ops {
                    if let Some(idx) = nested.op_container_mutate_const_idx(op)
                        && let Some(ValueView::Str(name)) =
                            nested.constants.get(idx as usize).map(Value::view)
                        && !name.starts_with('@')
                        && !name.starts_with('%')
                        && !name.starts_with('&')
                        && !nested.locals.iter().any(|l| l.as_str() == name.as_str())
                        && let Some(&slot) = locals_map.get(name.as_str())
                    {
                        self.needs_env_sync[slot] = true;
                    }
                }
            }
            // A NAMED sub (`sub f { ... }`) is not embedded in
            // `closure_compiled_codes` — it is registered from its plan via a
            // `RegisterDecl` op, so its body reads an enclosing lexical
            // (`my $base = 100; sub f { $base + 1 }`) from this frame's env by
            // name at call time. Its body is compiled at the declaration,
            // though, so the compiler resolves that body's by-name reads to
            // this frame's slots (`lazy_body_env_sync_slots`) and marks the plan
            // bounded (#10960, `compiler/lazy_body_env_sync.rs`); fold just
            // those slots. A class whose registration channels are all
            // enumerable is bounded the same way (#10999). Any other
            // registration — a role, a computed name, a body that failed to
            // compile or reads names no scan can bound — still conservatively
            // keeps every local of the frame env-synced.
            for &slot in &self.lazy_body_env_sync_slots {
                if let Some(b) = self.needs_env_sync.get_mut(slot as usize) {
                    *b = true;
                }
            }
            let defines_lazy_body = self.ops.iter().any(|op| match op {
                OpCode::RegisterDecl(idx) => !self.bounded_lazy_decl_plans.contains(idx),
                // A deferred END body (`PhaserEnd`, run after the frame
                // exits) and a compile-time BEGIN/CHECK body (`CheckPhaser`)
                // reconstruct the installing frame's lexicals BY NAME from
                // env, not from `self.locals` — exactly like a lazy sub
                // body. Under the gate a top-level `my $hist` mutated only
                // through these phasers skips its env mirror, so each phaser
                // reads a stale value and the accumulation is lost (roast
                // S04-phasers/interpolate.t: END sees `E`, not `BCIE`).
                OpCode::PhaserEnd { .. } | OpCode::CheckPhaser { .. } => true,
                // An `augment` installs its methods from the stashed AST and
                // compiles them when called, so their reads and writes of this
                // frame's lexicals go by name through env, as a lazy sub
                // body's do (#19795: `augment class Str { method bump {
                // $n++ } }` left a slot-only `$n` at 0).
                OpCode::AugmentClass { .. } => true,
                _ => false,
            });
            // A frame that installs a CONTROL handler (every one runs INLINE at a
            // deep `warn` raise site since #9510,
            // `CONTROL { default { $out ~= .Str; .resume } }`) has its handler run
            // INLINE at a deep `warn` raise site (`try_control_inline`),
            // which reconstructs the installing frame's locals FROM ENV by name (the
            // cross-frame store) because `self.locals` is the deep raise-site frame.
            // Under the gate a plain `my $out = ''` in this frame skips its env
            // mirror, so the handler reconstructs a stale `$out` and its `~=` is
            // lost. Keep every local of such a frame env-synced (gate-ON only; the
            // installing frame is a block/main frame, never a hot loop).
            // ADR-0072: the same reasoning for a frame that installs a CATCH
            // handler — every one runs INLINE at a deep `die` throw site
            // (Slice 3), reconstructing this frame's locals from env by name, so
            // `CATCH { default { $log ~= "H"; .resume } }` needs `$log` mirrored
            // there too.
            let installs_resume_control = self.ops.iter().any(|op| {
                matches!(
                    op,
                    OpCode::TryCatch {
                        control_start,
                        body_end,
                        ..
                    } if control_start < body_end
                ) || matches!(
                    op,
                    OpCode::TryCatch {
                        explicit_catch: true,
                        catch_start,
                        control_start,
                        ..
                    } if catch_start < control_start
                )
            });
            // A frame holding an interpolating regex or a dynamic substitution
            // replacement reads its locals by name from env in another frame or
            // re-entrantly; see `holds_interpolating_regex` /
            // `holds_dynamic_substitution`.
            if defines_lazy_body
                || installs_resume_control
                || self.holds_interpolating_regex()
                || self.holds_dynamic_substitution()
                || self.holds_indirect_regex_lookup()
            {
                self.needs_env_sync.iter_mut().for_each(|b| *b = true);
            }
        }
        // ADR-0018: each env-by-name consumer now publishes exactly the slots
        // its analysis selected. Block restore retains lexical slot identity,
        // so the presence of a block no longer forces a frame-wide blanket.
        for slot in 0..n {
            self.needs_env_sync[slot] |= self
                .env_consumer_slots
                .for_loop
                .get(slot)
                .copied()
                .unwrap_or(false)
                || self
                    .env_consumer_slots
                    .block_scope
                    .get(slot)
                    .copied()
                    .unwrap_or(false)
                || self
                    .env_consumer_slots
                    .block_local_scope
                    .get(slot)
                    .copied()
                    .unwrap_or(false)
                || self
                    .env_consumer_slots
                    .gather
                    .get(slot)
                    .copied()
                    .unwrap_or(false)
                || self
                    .env_consumer_slots
                    .package_scope
                    .get(slot)
                    .copied()
                    .unwrap_or(false);
        }
    }

    /// Scan this code's ops for reflective by-name access to a caller frame's
    /// lexicals (`CALLER::`/`OUTER::`, symbolic deref, pseudo-stash, indirect
    /// code lookup, `EVAL`/`EVALFILE`), setting both the process-global
    /// [`REFLECTIVE_NAME_ACCESS_SEEN`] flag and this chunk's own
    /// [`Self::needs_reflective_capture`]. Runs unconditionally at finalize
    /// (before the `needs_env_sync` early returns) so both cover loop/block
    /// frames and zero-local frames too. Both are monotonic: only ever set
    /// `true`.
    ///
    /// The global flag says "somewhere in this *program* a lexical may be
    /// reached by a dynamic name"; the per-chunk flag says it of one chunk.
    /// `capture_closure_env` needs the second: with the global latch alone, a
    /// single `EVAL` anywhere — including inside a module the program never
    /// calls into, e.g. upstream `Test.rakumod`'s `throws-like` — made EVERY
    /// closure in the process capture the whole visible env by name, so both
    /// the creation-time flatten and the per-call capture merge became linear
    /// in the importing scope's size (#7565).
    /// Whether the `IndirectTypeLookup` at `ip` looks up a constant name
    /// that cannot be a variable: no sigil, pushed by the op right before it.
    // Cost: O(m), m = bytes of the constant name.
    fn indirect_lookup_names_type(&self, ip: usize) -> bool {
        let const_str = |idx: u32| match self.constants.get(idx as usize).map(Value::view) {
            Some(ValueView::Str(name)) => Some(name),
            _ => None,
        };
        match ip.checked_sub(1).and_then(|p| self.ops.get(p)) {
            Some(OpCode::LoadConst(idx)) => const_str(*idx)
                .is_some_and(|name| !name.is_empty() && !name.starts_with(['$', '@', '%', '&'])),
            // `::("VERS::$_")`: an interpolation whose first part is a constant
            // package prefix names a member of that package, never a lexical
            // (#17998).
            Some(OpCode::StringConcat(n)) => self
                .string_concat_first_const(ip - 1, *n as usize)
                .and_then(const_str)
                .is_some_and(|prefix| names_package_member_prefix(&prefix)),
            _ => false,
        }
    }

    /// Whether this body is a straight line of local reads and `nqp::` ops
    /// that name no lexical, and none of the locals it reads is the frame
    /// fixture `?CLASS` / `?ROLE`: it cannot observe a role's type parameters,
    /// the role package's statics or the class a `::?CLASS` invocant captured
    /// (`CArray`'s `ASSIGN-POS` / `AT-POS` are `nqp::bindpos_n(self, $pos,
    /// $value)`), so a call may skip binding them (#16215).
    // Cost: O(n), n = ops of the chunk.
    pub fn ignores_role_context(&self) -> bool {
        self.closure_compiled_codes.is_empty()
            && self.ops.iter().all(|op| self.op_ignores_role_context(op))
    }

    /// Whether `op` is one a [`Self::ignores_role_context`] body may hold: a
    /// read of a local other than `?CLASS` / `?ROLE`, an `nqp::` op that names
    /// no lexical, or a decontainerization of the stack top.
    // Cost: O(1).
    pub fn op_ignores_role_context(&self, op: &OpCode) -> bool {
        match op {
            OpCode::GetLocal(slot) => self
                .locals
                .get(*slot as usize)
                .is_some_and(|name| !matches!(name.as_str(), "?CLASS" | "?ROLE")),
            OpCode::NqpOp { id, .. } => !nqp_op_names_lexical(*id, false),
            OpCode::NqpIsTypeC(_) => true,
            // A non-rw routine decontainerizes a tail call's result
            // (`compile_tail_expr`); that reads the stack top only.
            OpCode::DerefContainer => true,
            _ => false,
        }
    }

    /// Whether the local named `name` is mirrored into `env` on store
    /// (`needs_env_sync`): some by-name reader of this frame can read it.
    // Cost: O(l), l = locals of the chunk.
    pub fn local_needs_env_sync(&self, name: &str) -> bool {
        self.locals
            .iter()
            .position(|l| l == name)
            .and_then(|slot| self.needs_env_sync.get(slot).copied())
            .unwrap_or(false)
    }

    /// Whether this routine's parameters -- and the stores to its slot-only
    /// locals -- must be mirrored into `env` by name: a reflective op that can reach another frame's lexical exists
    /// somewhere, or this chunk (or a closure nested in it) looks one up by a
    /// runtime string (`EVAL`, ...). An `EVAL` in an unrelated routine -- as in
    /// every program that loads `JSON::Fast` -- does not make this routine's
    /// parameters pay the env write (#14337).
    // Cost: O(1).
    #[inline]
    pub fn mirrors_all_params(&self) -> bool {
        // A body stashed in `stmt_pool` that runs by name against the live env
        // (phasers of a `map` block, trait arguments, enum/subset declarations
        // ...) can name any lexical of this chunk; a closure literal with a
        // compiled body reads its upvalues instead (#19751).
        NON_EVAL_REFLECTIVE_SEEN.load(Ordering::Relaxed)
            || self.needs_reflective_capture
            || self.stmt_pool_runs_by_name()
    }

    /// Whether every `SymbolicDeref` of this chunk is spelled
    /// `&CALLER::LEXICAL::(..)`: the constant `CALLER::LEXICAL::` is loaded
    /// once per deref and the name is spliced after it, so the counts agree. A
    /// chunk that also derefs a name it computes whole (`::($n)`) disagrees and
    /// keeps the process-wide latch.
    // Cost: O(n), n = ops in this chunk.
    fn symbolic_derefs_name_caller_lexical(&self) -> bool {
        let loads = self
            .ops
            .iter()
            .filter(|op| {
                matches!(op, OpCode::LoadConst(idx)
                if matches!(
                    self.constants.get(*idx as usize).map(Value::view),
                    Some(ValueView::Str(name)) if name.as_str() == "CALLER::LEXICAL::"
                ))
            })
            .count();
        let derefs = self
            .ops
            .iter()
            .filter(|op| matches!(op, OpCode::SymbolicDeref { .. }))
            .count();
        derefs != 0 && derefs == loads
    }

    pub fn scan_reflective_name_access(&mut self) {
        let mut own_reflective = false;
        // Whether a reflective op other than `EVAL` was seen: only those latch
        // the process-global flag (see `eval_reads_own_scope_only`).
        let mut latch_reflective = false;
        // Whether a reader of the immediate caller's frame was seen (see
        // `CALLER_FRAME_READ_SEEN`).
        let mut caller_read = false;
        // Whether one of those readers can reach past the immediate caller
        // (see `DEEP_CALLER_READ_SEEN`).
        let mut deep_caller_read = false;
        // Computed on the first `SymbolicDeref`: whether every one in this
        // chunk is the `&CALLER::LEXICAL::(..)` spelling.
        let mut derefs_read_caller_lexical: Option<bool> = None;
        // Whether a reader of a frame past the immediate caller was seen: it
        // needs the caller frames recorded (`caller_read`) and keeps the
        // process-global reflective latch.
        let mut deep_frame_read = false;
        for (i, op) in self.ops.iter().enumerate() {
            let mut is_eval = false;
            let mut op_reads_caller = false;
            let reflective = match op {
                // The immediate caller's frame, by a statically visible
                // spelling: no routine has to mirror its parameters for it,
                // because `push_caller_env` copies the light caller's
                // slot-only parameters into the entry it pushes (#14337).
                OpCode::GetCallerVar { depth: 1, .. }
                | OpCode::SetCallerVar {
                    depth: 1,
                    callers: false,
                    ..
                } => {
                    op_reads_caller = true;
                    true
                }
                OpCode::CallerVarCell { .. } => {
                    op_reads_caller = true;
                    deep_caller_read = true;
                    true
                }
                // Under 6.e it searches outward from the immediate caller.
                OpCode::GetCallersVar {
                    depth: 1,
                    cascade: false,
                    ..
                }
                | OpCode::SetCallerVar { depth: 1, .. } => {
                    op_reads_caller = true;
                    deep_caller_read = true;
                    true
                }
                // `$CALLER::CALLER::x` reads a frame past the immediate
                // caller: every call between here and that frame must record
                // its calling frame, the light calls included
                // (`push_light_call_caller_frame`, gated on
                // `CALLER_FRAME_READ_SEEN`), or the depth counts the wrong
                // frame (#20517). It still latches the process-global flag
                // below, as every deeper reader did before.
                OpCode::GetCallerVar { depth, .. }
                | OpCode::GetCallersVar { depth, .. }
                | OpCode::SetCallerVar { depth, .. }
                    if *depth >= 2 && *depth != CLIENT_CALLER_DEPTH =>
                {
                    deep_caller_read = true;
                    deep_frame_read = true;
                    true
                }
                OpCode::GetPseudoStash(name_idx) | OpCode::GetPseudoStashKeyed(name_idx)
                    if matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(name)) if name.as_str() == "CALLER::"
                    ) =>
                {
                    op_reads_caller = true;
                    true
                }
                // `DYNAMIC::<$x>` finds an `is dynamic` lexical in any calling
                // frame, the immediate one first.
                OpCode::GetPseudoStash(name_idx)
                | OpCode::GetPseudoStashKeyed(name_idx)
                | OpCode::SymbolicDerefStore(name_idx)
                | OpCode::CallFunc { name_idx, .. }
                    if matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(name)) if matches!(
                            name.as_str(),
                            "DYNAMIC::"
                                | "__mutsu_dynamic_entry"
                                | "__mutsu_dynamic_bind"
                                | "__mutsu_caller_entry"
                        )
                    ) =>
                {
                    op_reads_caller = true;
                    deep_caller_read = true;
                    true
                }
                // `nqp::getlexcaller('$/')` reads a lexical as the calling frames
                // see it (EEL's exported `&make`, #16888); `nqp::bindlexdyn`
                // binds the calling frames' dynamic, so a routine running it
                // must be called with its callers' envs pushed even when it
                // takes arguments (the light positional call skips them, #17452).
                OpCode::NqpOp { id, .. }
                    if matches!(
                        crate::nqp_op_ids::nqp_op_name(*id),
                        "getlexcaller" | "bindlexdyn"
                    ) =>
                {
                    op_reads_caller = true;
                    deep_caller_read = true;
                    true
                }
                OpCode::SymbolicDeref { .. }
                    if *derefs_read_caller_lexical
                        .get_or_insert_with(|| self.symbolic_derefs_name_caller_lexical()) =>
                {
                    op_reads_caller = true;
                    true
                }
                // `::($name)` / `::('$x')` names a lexical by string unless
                // its operand is a constant type name (`::('Int')`,
                // `::('Foo::Bar')`): a sigiled constant or a name computed at
                // run time may be a variable of the running frame (#13595).
                // Like `EVAL`, the lookup resolves in the scope it is written
                // in and the scopes enclosing it (`resolve_indirect_type_name`
                // answers no `CALLER::`/`DYNAMIC::` spelling), so it marks this
                // chunk -- and, through `static_name_lookup`, the code
                // declaring it -- without the process-wide latch. One
                // `BEGIN ::($_).setup(...)` in SBOM::enums latched it and put
                // every `my` declaration of every program loading the module
                // on the env-mirroring path (#18020).
                OpCode::IndirectTypeLookup => {
                    let names_lexical = !self.indirect_lookup_names_type(i);
                    is_eval = names_lexical;
                    names_lexical
                }
                // `PROCESS::<$x>` reads the process's dynamic variables (`$*x`,
                // the env keys that start with `*`), which are never
                // slot-only, so no frame has to mirror a local into `env` for
                // it. One such read (Cro's `UnhandledErrorReporter`) latched
                // the process-global flag and put every `my` declaration of
                // every other chunk on the env-mirroring path (#9170).
                OpCode::GetPseudoStash(name_idx) | OpCode::GetPseudoStashKeyed(name_idx)
                    if matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(name)) if name.as_str() == "PROCESS::"
                    ) =>
                {
                    false
                }
                // `UNIT::`, `MY::`, `OUTER::`, `OUR::`, `CORE::`, a package's
                // `Foo::` ... name a scope that lexically encloses the code (or
                // a package, which holds no frame's lexical): like `EVAL`, they
                // reach no unrelated routine's frame, so they mark this chunk
                // -- and, through `static_name_lookup`, the code declaring it
                // -- without the process-wide latch. One `UNIT::` read in
                // String::Utils' `sub EXPORT` latched it and put every `my`
                // declaration of every program loading the module on the
                // env-mirroring path (#17998).
                OpCode::GetPseudoStash(name_idx) | OpCode::GetPseudoStashKeyed(name_idx)
                    if matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(name)) if pseudo_stash_names_enclosing_scope(name.as_str())
                    ) =>
                {
                    is_eval = true;
                    true
                }
                OpCode::GetCallerVar { .. }
                | OpCode::GetCallersVar { .. }
                | OpCode::GetOuterVar { .. }
                | OpCode::GetCallerOuterVar { .. }
                | OpCode::GetPseudoStash(_)
                | OpCode::GetPseudoStashKeyed(_)
                | OpCode::GetLexicalStash { .. }
                | OpCode::SymbolicDeref { .. }
                | OpCode::SymbolicDerefStore(_)
                // `::('$x') = v` names its target by string as the read does.
                | OpCode::IndirectTypeLookupStore
                | OpCode::IndirectCodeLookup(_) => true,
                // `nqp::getlex`/`bindlex` (and their native forms) name a
                // lexical of the running frame by a runtime string, so the
                // frame's slots must be mirrored into `env` like for `EVAL`.
                OpCode::NqpOp { id, .. } => nqp_op_names_lexical(*id, false),
                // `EVAL`/`EVALFILE`/`repl` are reflective whichever call shape the
                // call site compiled to. A statement-position call once had
                // its own opcodes (`ExecCall`/`ExecCallPairs`, since retired);
                // missing those here left the READ side of EVAL's caller-lexical
                // visibility working only when an EVAL happened to also
                // appear in tail position somewhere in the same compiled
                // chunk (see `todo/tickets/repl-routine-unimplemented.md` /
                // `news/2026-08/eval-read-side-caller-lexicals.md`): with no
                // tail-form EVAL anywhere, this flag never latched, so a
                // plain lexical's `SetLocal` never mirrored into `env` and a
                // later `EVAL 'say $x'` -- which resolves `$x` by name
                // against `env`, having no compile-time knowledge of the
                // caller's local slots -- read the stale placeholder instead
                // of the live value.
                OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => {
                    is_eval = matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(name))
                            if matches!(name.as_str(), "EVAL" | "EVALFILE" | "repl")
                    );
                    is_eval
                }
                // The method form `$code.EVAL` resolves the caller's lexicals
                // the same way; missing it left a top-level `my $x` unmirrored,
                // so `Q{ $x }.EVAL` read `Any` unless some other chunk (a `use`d
                // module's own `EVAL`) had latched the global flag (#11399).
                OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => {
                    is_eval = matches!(
                        self.constants.get(*name_idx as usize).map(Value::view),
                        Some(ValueView::Str(name)) if compiles_in_caller_scope(name.as_str())
                    );
                    is_eval
                }
                _ => false,
            };
            if reflective {
                own_reflective = true;
                if op_reads_caller {
                    caller_read = true;
                } else if !is_eval {
                    latch_reflective = true;
                }
            }
        }
        // Code embedded in a regex or a substitution replacement that looks a
        // name up indirectly (`/ <?{ EVAL '$x' }> /`, `s/x/{ ::($n) }/`) is
        // the same reflective access, only compiled from the regex text at
        // match time instead of into this chunk's ops (#9293).
        if !latch_reflective && self.holds_indirect_regex_lookup() {
            own_reflective = true;
            latch_reflective = true;
        }
        if deep_frame_read {
            latch_reflective = true;
            CompileLatch::CallerFrameRead.set();
        }
        if deep_caller_read {
            CompileLatch::DeepCallerRead.set();
        }
        // `callframe(N)` reads the frame N levels out, so every call must
        // record the frame it is made from, the light calls included, and a
        // `.my` reader needs bytecode frames (#21699). Recording defers copying
        // the frame's slot-only locals until a reader asks
        // (`CallFrameEntry::flush_deferred`).
        if self.calls_callframe() {
            if !caller_read {
                CompileLatch::CallerFrameRead.set();
            }
            // Only `.my` needs a bytecode frame: a TRIR frame's routine-stack
            // entry answers `.code`, `.file` and `.line`. (`Test` reads
            // `.line` and `.file` of every frame on a failure, and must not
            // keep every test program off TRIR.)
            if self
                .constants
                .iter()
                .any(|c| matches!(c.view(), ValueView::Str(s) if s.as_str() == "my"))
            {
                CompileLatch::Callframe.set();
            }
        }
        if caller_read {
            CompileLatch::CallerFrameRead.set();
            // Reached through `push_caller_env`, never the light paths.
            self.uses_callframe = true;
        }
        if own_reflective {
            CompileLatch::ReflectiveNameAccess.set();
        }
        if latch_reflective {
            CompileLatch::NonEvalReflective.set();
        }
        // The spellings that name a lexical by string, as opposed to running
        // a stashed body against the live env (see `static_name_lookup`).
        const NAME_LOOKUP_CONSTANTS: [&str; 7] =
            ["EVAL", "EVALFILE", "AST", "MY", "OUTER", "LEXICAL", "UNIT"];
        // Or'd into a preset value: the compiler presets it for a code that
        // declares a routine naming lexicals by string
        // (`Compiler::note_routines_naming_lexicals`).
        self.static_name_lookup |= own_reflective
            || self
                .ops
                .iter()
                .any(|op| matches!(op, OpCode::IndirectTypeLookup))
            || self.constants.iter().any(|c| {
                matches!(c.view(), ValueView::Str(s) if NAME_LOOKUP_CONSTANTS.contains(&s.as_str()))
            })
            || self
                .closure_compiled_codes
                .iter()
                .any(|c| c.static_name_lookup)
            || self.type_chunks_name_lexicals_by_string();
        self.needs_reflective_capture |=
            own_reflective || self.static_name_lookup || self.chunk_reflective_capture_traits();
    }

    /// A frame that constructs a regex value which interpolates a lexical
    /// (`/ ... $script ... /`) may have that regex matched in a DIFFERENT
    /// frame — e.g. `like $err, / ... $script ... /` matches inside `like`,
    /// whose `interpolate_regex_scalars` resolves `$script` from the
    /// name-keyed env (the cross-frame store), not this frame's slots. Under
    /// the gate a plain `my $script = ...` skips its env mirror, so the
    /// interpolation reads a stale/empty value. Keep every local of a frame
    /// that holds an interpolating regex constant env-synced (gate-ON only;
    /// the pattern is checked with the same conservative `regex_pattern_is_
    /// static` used for the match cache, so a static regex folds nothing).
    // Cost: O(c), c = constants of this chunk (plus pattern length per regex).
    pub fn holds_interpolating_regex(&self) -> bool {
        self.constants.iter().any(|c| {
            matches!(
                c.view(),
                ValueView::Regex(p) if Self::regex_source_interpolates(p.as_str())
            )
        })
    }

    /// Whether a regex source text interpolates something (the conservative
    /// `regex_pattern_is_static` test of the match cache).
    // Cost: O(p), p = length of the pattern.
    fn regex_source_interpolates(pattern: &str) -> bool {
        !crate::regex_source_scan::regex_pattern_is_static(pattern)
    }

    /// A frame that runs a substitution with a DYNAMIC replacement
    /// (`s/^(.)/{ $a++ }/`, `s/x/$a/`) re-entrantly evaluates that
    /// replacement, which reads/writes the referenced lexicals BY NAME from
    /// the env (the closure-carried cross-frame store), not this frame's
    /// slots. The same holds for an interpolating substitution *pattern*
    /// (`s:g/$from/$to/`): it is kept as source text, not as a regex
    /// constant, so `holds_interpolating_regex` does not see it, and its
    /// names are resolved from the env when the substitution runs.
    /// Under the gate a `state $a = 0` (or plain `my`) in this frame skips
    /// its env mirror, so the replacement reads a stale value and the
    /// closure's state save-back stores it back (roast S04-declarations/
    /// state.t: `state $a` bumped inside `s///` stays 0). Keep every local
    /// of such a frame env-synced (gate-ON only; a substitution frame is not
    /// a hot arithmetic loop). A purely literal replacement folds nothing.
    // Cost: O(n + p), n = ops of this chunk, p = total length of its
    // substitution patterns.
    pub fn holds_dynamic_substitution(&self) -> bool {
        self.ops.iter().any(|op| {
            let (pattern_idx, repl_idx) = match op {
                OpCode::Subst {
                    pattern_idx,
                    replacement_idx,
                    ..
                }
                | OpCode::NonDestructiveSubst {
                    pattern_idx,
                    replacement_idx,
                    ..
                } => (*pattern_idx, *replacement_idx),
                _ => return false,
            };
            let dynamic_pattern = self
                .constants
                .get(pattern_idx as usize)
                .is_some_and(|c| match c.view() {
                    ValueView::Str(p) => Self::regex_source_interpolates(p.as_str()),
                    _ => false,
                });
            dynamic_pattern
                || self
                    .constants
                    .get(repl_idx as usize)
                    .map(|c| match c.view() {
                        ValueView::Str(s) => s.contains(['$', '@', '%', '&', '{']),
                        _ => true,
                    })
                    .unwrap_or(false)
        })
    }

    /// Whether a regex literal or a substitution of this chunk embeds code that
    /// looks a name up indirectly (`EVAL`, `::($n)`, a pseudo-package), which
    /// no scan of its text can bound. Such a chunk is reflective: its locals
    /// keep their store-side env mirror, which is what those lookups read (the
    /// `~~` op no longer publishes the whole frame for them).
    // Cost: O(c + p), c = constants and ops of this chunk, p = total source
    // length of its code-bearing regexes and replacements.
    pub fn holds_indirect_regex_lookup(&self) -> bool {
        use crate::regex_source_scan::regex_source_has_indirect_lookup as indirect;
        let in_constants = self.constants.iter().any(|c| match c.view() {
            ValueView::Regex(p) => indirect(p.as_str(), false),
            ValueView::RegexWithAdverbs(a) => indirect(a.pattern.as_str(), false),
            _ => false,
        });
        in_constants
            || self.ops.iter().any(|op| {
                let (pattern_idx, replacement_idx) = match op {
                    OpCode::Subst {
                        pattern_idx,
                        replacement_idx,
                        ..
                    }
                    | OpCode::NonDestructiveSubst {
                        pattern_idx,
                        replacement_idx,
                        ..
                    } => (*pattern_idx, *replacement_idx),
                    _ => return false,
                };
                let text = |idx: u32| match self.constants.get(idx as usize).map(Value::view) {
                    Some(ValueView::Str(s)) => Some(s),
                    _ => None,
                };
                text(pattern_idx).is_some_and(|p| indirect(p.as_str(), false))
                    || text(replacement_idx).is_some_and(|r| indirect(r.as_str(), true))
            })
    }

    /// The per-chunk half of [`Self::scan_reflective_name_access`]: everything
    /// beyond this chunk's own reflective ops that still forces a whole-env
    /// capture. Deliberately wider than the global latch's op scan, because a
    /// missed case here is a silently truncated lexical view rather than the
    /// merely-conservative over-set the global flag can afford.
    fn chunk_reflective_capture_traits(&self) -> bool {
        // A `callframe`/`callframes` observer reads its caller frame's
        // lexicals by name (`callframe.my<$x>`), which no free-var scan sees.
        if self.uses_callframe {
            return true;
        }
        // `gather` stashes its body in `stmt_pool` and runs it by name against
        // the live env, so it is not in `closure_compiled_codes` and the nested
        // scan below cannot see which lexicals it reads.
        if self
            .ops
            .iter()
            .any(|op| matches!(op, OpCode::MakeGather(..) | OpCode::PackageScope { .. }))
        {
            return true;
        }
        // Constant-pool scan, the same sound over-approximation `reads_topic`
        // uses: it catches the reflective spellings that do NOT compile to one
        // of the ops above — `$code.EVAL` and `&::($n)` as method calls, a
        // pseudo-stash named through a string, an `EVAL` reached from a body
        // this chunk only stashes. A stray literal of the same text costs one
        // chunk its filtered capture, which is conservative, never wrong.
        const REFLECTIVE_NAMES: [&str; 12] = [
            "EVAL",
            "EVALFILE",
            "AST",
            "CALLER",
            "CALLERS",
            "OUTER",
            "LEXICAL",
            "DYNAMIC",
            "MY",
            "UNIT",
            "SETTING",
            "callframe",
        ];
        if self.constants.iter().any(
            |c| matches!(c.view(), ValueView::Str(s) if REFLECTIVE_NAMES.contains(&s.as_str())),
        ) {
            return true;
        }
        // A closure literal nested here captures from an env this chunk's own
        // frame supplies, so its need is this chunk's need too.
        self.closure_compiled_codes
            .iter()
            .any(|c| c.needs_reflective_capture)
    }

    /// Whether this chunk calls `callframe` by name.
    // Cost: O(n), n = ops in the chunk.
    fn calls_callframe(&self) -> bool {
        self.ops.iter().any(|op| match op {
            OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => matches!(
                self.constants.get(*name_idx as usize).map(Value::view),
                Some(ValueView::Str(name)) if name.as_str() == "callframe"
            ),
            _ => false,
        })
    }

    /// The constant-pool index naming the variable an op reads/writes by name,
    /// for the GetGlobal-family opcodes that resolve against the env.
    ///
    /// `GetUpvalue` is included so that `compute_free_vars` is IDEMPOTENT under
    /// upvalue promotion. `compute_upvalues` rewrites a read-only free scalar's
    /// `GetGlobal(name)` into `GetUpvalue { index, name_idx }`; a *second*
    /// `compute_free_vars` over the rewritten ops (which happens whenever
    /// `compute_needs_env_sync` is re-run on already-promoted code — e.g.
    /// `Compiler::compile_method_body`'s explicit call after
    /// `compile_routine_closure_body` already promoted) would otherwise find no
    /// name-bearing op for that variable at all and silently RESET
    /// `free_var_syms` to empty, losing the capture record while
    /// `upvalue_syms` still names it. The fused upvalue reads
    /// (`IndexUpvalue`, `KeyUpvalue`) name their variable the same way: a
    /// method body re-run through `compute_free_vars` after the fusion lost
    /// `@var`/`%var` captures and read them as `Nil`.
    pub fn op_name_const_idx(op: &OpCode) -> Option<u32> {
        match op {
            OpCode::GetUpvalue { name_idx: idx, .. }
            | OpCode::GetUpvalueDeferred { name_idx: idx, .. }
            | OpCode::IndexUpvalue { name_idx: idx, .. }
            | OpCode::KeyUpvalue { name_idx: idx, .. }
            | OpCode::KeyUpvalueAt { name_idx: idx, .. }
            | OpCode::GetGlobal(idx, _)
            | OpCode::GetLexFree { name_idx: idx, .. }
                | OpCode::GetLexFreeDeferred { name_idx: idx, .. }
            | OpCode::BindLocalScalar {
                lex_free: true,
                name_idx: idx,
                ..
            }
            | OpCode::GetGlobalDeferred(idx, _)
            | OpCode::GetScalarContainer { name_idx: idx, .. }
            | OpCode::SetGlobal(idx, _)
            | OpCode::SetUpvalue { name_idx: idx, .. }
            | OpCode::SetGlobalRaw { name_idx: idx, .. }
            | OpCode::PostIncrement(idx, _)
            | OpCode::PostDecrement(idx, _)
            | OpCode::PreIncrement(idx, _)
            | OpCode::PreDecrement(idx, _)
            | OpCode::GetArrayVar(idx)
            | OpCode::GetHashVar(idx)
            | OpCode::AssignExpr(idx, _)
            | OpCode::TopicDotAssign(idx)
            | OpCode::AtomicCompoundVar { name_idx: idx, .. }
            | OpCode::IndexAssignExprNamed { name_idx: idx, .. }
            | OpCode::IndexAssignLocal { name_idx: idx, .. }
            | OpCode::IndexAssignExprNested { name_idx: idx, .. }
            | OpCode::IndexAssignDeepNested { name_idx: idx, .. }
            | OpCode::MultiDimIndexAssign { name_idx: idx, .. }
            | OpCode::MultiDimIndexAssignNested { name_idx: idx, .. }
            | OpCode::IndexElemAutoviv { name_idx: idx, .. }
            // Element delete / increment mutate the named container in place
            // like an element assign: a scalar `$x` holding the container must
            // be captured too, or a closure run after its frame is gone (a
            // deferred `.map` the caller sinks) mutates a stale copy.
            | OpCode::DeleteIndexNamed(idx, _, _)
            | OpCode::PostIncrementIndex(idx, ..)
            | OpCode::PostDecrementIndex(idx, ..)
            | OpCode::PreIncrementIndex(idx, ..)
            | OpCode::PreDecrementIndex(idx, ..)
            | OpCode::DoesVar { name_idx: idx, is_bareword: false, .. } => Some(*idx),
            _ => None,
        }
    }

    /// The constant-pool index naming the variable an op *writes* by name
    /// (assignment / increment / decrement). Subset of `op_name_const_idx` that
    /// excludes pure reads. Used to compute `free_var_writes` /
    /// `captured_mutated_locals`. NOTE: declaration (`SetLocal` after
    /// `MarkVarDeclContext`) and own-local reassignment (`AssignExprLocal`) are
    /// slot-based and handled separately by the caller.
    /// A name that is NOT a lexical free variable: an attribute accessor
    /// (`$.x` → `.x`, `$!x` → `!x`, `@.x`/`@!x`/`%.x`/`%!x`), `self`, a special
    /// twigil var (`$*foo`, `$?FILE`, `$^a`), or a compiler-internal temporary.
    /// Such names resolve via `self`/dynamic scope/internals, never the
    /// enclosing lexical env, so they must be excluded from the free-var
    /// read/write classification (otherwise e.g. `method inc { $.count++ }`
    /// mis-records `.count` as a captured-outer write and the redispatch
    /// writeback corrupts the rw attribute update — #3658).
    pub fn is_non_lexical_name(name: &str) -> bool {
        name == "self"
            || name == "__ANON_STATE#"
            || name == "?CLASS"
            || name == "?ROLE"
            || name == "_"
            || name == "!"
            || name == "/"
            || name.starts_with('!')
            || name.starts_with('.')
            || name.starts_with("@!")
            || name.starts_with("@.")
            || name.starts_with("%!")
            || name.starts_with("%.")
            || name.starts_with("__mutsu_")
            || name.starts_with('*')
            || name.starts_with('?')
            || name.starts_with('^')
    }

    /// A name that names an instance attribute via its twigil (`$!x` → `!x`,
    /// `$.x` → `.x`, and the `@!`/`@.`/`%!`/`%.` array/hash forms). These resolve
    /// through `self`, never the enclosing lexical env, so a *write* to one is an
    /// attribute mutation — NOT a captured-outer free-var write. Narrower than
    /// `is_non_lexical_name`: it deliberately does NOT cover dynamic (`$*x`) or
    /// special (`$?x`/`$^x`) vars, which must stay in `free_var_writes` to keep
    /// the redispatch writeback gate (#3658).
    fn is_attribute_accessor_name(name: &str) -> bool {
        name == "self"
            || name.starts_with('!')
            || name.starts_with('.')
            || name.starts_with("@!")
            || name.starts_with("@.")
            || name.starts_with("%!")
            || name.starts_with("%.")
    }

    /// The variable a `$x ~~ s///` / `$x ~~ tr///` at `pos` writes back by
    /// name once its destructive right-hand side has rewritten the topic
    /// alias (`SmartMatchLhs::Var`). A closure doing that to a captured `$x`
    /// writes `$x`, which must therefore be a shared cell (ADR-12529 §3,
    /// slice 33).
    // Cost: O(r), r = ops in the smartmatch's right-hand side.
    fn smartmatch_writeback_name(&self, pos: usize, op: &OpCode) -> Option<String> {
        let OpCode::SmartMatchExpr {
            lhs: Some(lhs),
            rhs_end,
            ..
        } = op
        else {
            return None;
        };
        let SmartMatchLhs::Var { name, .. } = lhs.as_ref() else {
            return None;
        };
        let rhs = self.ops.get(pos + 1..*rhs_end as usize)?;
        rhs.iter()
            .any(|op| matches!(op, OpCode::Subst { .. } | OpCode::Transliterate { .. }))
            .then(|| name.clone())
    }

    fn op_name_write_const_idx(&self, op: &OpCode) -> Option<u32> {
        match op {
            OpCode::GetScalarContainer { name_idx: idx, .. }
            | OpCode::SetGlobal(idx, _)
            | OpCode::SetUpvalue { name_idx: idx, .. }
            | OpCode::SetGlobalRaw { name_idx: idx, .. }
            | OpCode::PostIncrement(idx, _)
            | OpCode::PostDecrement(idx, _)
            | OpCode::PreIncrement(idx, _)
            | OpCode::PreDecrement(idx, _)
            | OpCode::AssignExpr(idx, _)
            | OpCode::TopicDotAssign(idx)
            | OpCode::AtomicCompoundVar { name_idx: idx, .. } => Some(*idx),
            // `$x does R` rebinds `$x` to the mixed-in value, as `=` does: a
            // closure that does it to a captured variable writes that
            // variable, which must therefore be a shared cell (ADR-0018). A
            // bareword target (`Apple does R`) names an enum key or a type.
            OpCode::DoesVar {
                name_idx: idx,
                is_bareword: false,
                ..
            } => Some(*idx),
            // A `for` over a `$`-held container's `.values`/`.kv`/`.pairs`
            // (`$_ = 7 for $b.values` on a BagHash) may write the updated
            // container back to `$b` by name (`vm_for_loop_body`), so a
            // closure that loops over a captured `$b` writes it
            // (ADR-12529 §3, slice 30). A `@`/`%` source is written in place.
            OpCode::TagContainerRef(idx, _) | OpCode::TagContainerRefReversed(idx, _) if matches!(self.constants.get(*idx as usize).map(Value::view), Some(ValueView::Str(name)) if !name.starts_with(['@', '%', '&'])) => {
                Some(*idx)
            }
            // `$obj<key> = value` may copy-on-write a user-class instance,
            // so its scalar container is a real write target for closure
            // capture analysis. `@`/`%` element stores remain in the separate
            // in-place-container lane below.
            OpCode::IndexAssignExprNamed { name_idx: idx, .. }
            | OpCode::IndexAssignLocal { name_idx: idx, .. }
            | OpCode::IndexAssignExprNested { name_idx: idx, .. }
            | OpCode::IndexAssignDeepNested { name_idx: idx, .. }
            | OpCode::MultiDimIndexAssign { name_idx: idx, .. }
            | OpCode::MultiDimIndexAssignNested { name_idx: idx, .. }
            | OpCode::IndexElemAutoviv { name_idx: idx, .. }
                if matches!(self.constants.get(*idx as usize).map(Value::view), Some(ValueView::Str(name)) if !name.starts_with(['@', '%', '&'])) =>
            {
                Some(*idx)
            }
            _ => None,
        }
    }

    /// Array/hash methods that mutate the receiver in place. A `CallMethodMut`
    /// with one of these on a `@`/`%` target is an in-place container write (not a
    /// name rebind), so it must count toward `free_var_container_writes`.
    fn is_mutating_container_method(method: &str) -> bool {
        matches!(
            method,
            "push" | "pop" | "shift" | "unshift" | "append" | "prepend" | "splice"
        )
    }

    /// The constant-pool index naming a `@`/`%` container that `op` mutates IN
    /// PLACE (element/index assignment, or a mutating method like `push`). These
    /// are deliberately excluded from `op_name_write_const_idx` (they are not
    /// `SetGlobal` name rebinds); the caller filters for non-own `@`/`%` names and
    /// records them in `free_var_container_writes` to drive cell boxing.
    pub fn op_container_mutate_const_idx(&self, op: &OpCode) -> Option<u32> {
        match op {
            OpCode::IndexAssignExprNamed { name_idx, .. }
            | OpCode::IndexAssignLocal { name_idx, .. }
            | OpCode::IndexAssignExprNested { name_idx, .. }
            | OpCode::IndexAssignDeepNested { name_idx, .. }
            | OpCode::MultiDimIndexAssign { name_idx, .. }
            | OpCode::MultiDimIndexAssignNested { name_idx, .. }
            | OpCode::IndexElemAutoviv { name_idx, .. } => Some(*name_idx),
            // Element increment/decrement (`@a[$i]++`, `%h{$k}--`) and element
            // delete (`@a[$i]:delete`, `%h{$k}:delete`) mutate the container in
            // place exactly like element-assign — without these a closure whose
            // ONLY use of an outer aggregate is `%h{$k}++` / `:delete` never
            // captured it, so the mutation vanished once the closure escaped its
            // declaring frame (Track B T6 probe).
            OpCode::PostIncrementIndex(name_idx, ..)
            | OpCode::PostDecrementIndex(name_idx, ..)
            | OpCode::PreIncrementIndex(name_idx, ..)
            | OpCode::PreDecrementIndex(name_idx, ..) => Some(*name_idx),
            OpCode::DeleteIndexNamed(name_idx, _, _) => Some(*name_idx),
            OpCode::IndexAssignPseudoStashNamed { stash_name_idx, .. } => Some(*stash_name_idx),
            OpCode::IndexAssignPseudoStashKeyed { stash_name_idx } => Some(*stash_name_idx),
            OpCode::ArrayPush {
                target_name_idx, ..
            } => Some(*target_name_idx),
            OpCode::CallMethodMut {
                name_idx,
                target_name_idx,
                ..
            } => {
                if let Some(ValueView::Str(method)) =
                    self.constants.get(*name_idx as usize).map(Value::view)
                    && Self::is_mutating_container_method(&method)
                {
                    Some(*target_name_idx)
                } else {
                    None
                }
            }
            _ => None,
        }
    }

    /// Compute `free_var_syms`: the names this code references from an enclosing
    /// scope (GetGlobal-family ops whose name is not one of this code's own
    /// locals), unioned with the free variables of nested closures that are not
    /// resolved by this code's locals. Nested closures have already had their
    /// own `free_var_syms` computed (they are finalized before being embedded),
    /// so they are folded in directly without re-walking their ops.
    /// Extract sigil'd variable references (`$r`, `@a`, `%h`, `&rule`) from a
    /// regex pattern string, for closure free-variable analysis. Conservative: it
    /// over-approximates (an extra captured var is harmless), and skips capture
    /// references like `$0`/`$<name>` (sigil not followed by an identifier start).
    pub fn regex_interpolated_var_names(pattern: &str) -> Vec<String> {
        let bytes = pattern.as_bytes();
        let mut names = Vec::new();
        let mut i = 0;
        while i < bytes.len() {
            let c = bytes[i];
            if matches!(c, b'$' | b'@' | b'%' | b'&') {
                // A placeholder (`$^a`) is keyed with its `^` twigil, the way
                // the block's implicit signature names it.
                let twigil = usize::from(bytes.get(i + 1) == Some(&b'^'));
                let start_ident = i + 1 + twigil;
                if start_ident < bytes.len()
                    && (bytes[start_ident].is_ascii_alphabetic() || bytes[start_ident] == b'_')
                {
                    let mut j = start_ident;
                    while j < bytes.len() && (bytes[j].is_ascii_alphanumeric() || bytes[j] == b'_')
                    {
                        j += 1;
                    }
                    // Scalars ($x) are stored sigil-less in `locals`/`env` ("x"),
                    // while @/%/& lexicals keep their sigil. Match that convention
                    // so the free-var name lines up with the local slot / env key.
                    let name = if c == b'$' {
                        pattern[i + 1..j].to_string()
                    } else {
                        pattern[i..j].to_string()
                    };
                    names.push(name);
                    i = j;
                    continue;
                }
            }
            i += 1;
        }
        names
    }

    /// Kebab-case scalar names (`$current-decimal`) a regex pattern
    /// interpolates, spelled in full: an identifier continues over `-`/`'`
    /// followed by a letter or `_`, as in Raku's identifier grammar. Only the
    /// names that actually contain such a joiner are returned — the plain ones
    /// are [`Self::regex_interpolated_var_names`]'s. Over-approximates like it.
    // Cost: O(p), p = pattern length.
    pub fn regex_kebab_var_names(pattern: &str) -> Vec<String> {
        let bytes = pattern.as_bytes();
        let is_word = |b: u8| b.is_ascii_alphanumeric() || b == b'_';
        let is_start = |b: u8| b.is_ascii_alphabetic() || b == b'_';
        let mut names = Vec::new();
        let mut i = 0;
        while i < bytes.len() {
            if bytes[i] == b'$' && bytes.get(i + 1).copied().is_some_and(is_start) {
                let start = i + 1;
                let mut j = start;
                let mut joined = false;
                loop {
                    while j < bytes.len() && is_word(bytes[j]) {
                        j += 1;
                    }
                    if j + 1 < bytes.len()
                        && matches!(bytes[j], b'-' | b'\'')
                        && is_start(bytes[j + 1])
                    {
                        joined = true;
                        j += 1;
                        continue;
                    }
                    break;
                }
                if joined {
                    names.push(pattern[start..j].to_string());
                }
                i = j;
                continue;
            }
            i += 1;
        }
        names
    }

    /// Extract the names a regex literal must close over. Ordinary bare
    /// interpolation keeps the conservative prefix behavior of
    /// [`Self::regex_interpolated_var_names`] so live match-time bindings such
    /// as `$lookaround-value` are not snapshotted. Regex angle interpolations
    /// (`<$NAME>`), and code interpolations (`<{$NAME}>`), use Raku's complete
    /// kebab-case names and therefore need the full spelling here.
    pub fn regex_closure_var_names(pattern: &str) -> Vec<String> {
        let bytes = pattern.as_bytes();
        let mut names = Self::regex_interpolated_var_names(pattern);
        let mut i = 0;
        let mut code_depth = 0usize;
        while i < bytes.len() {
            if code_depth == 0 && bytes[i] == b'<' && bytes.get(i + 1) == Some(&b'{') {
                code_depth = 1;
                i += 2;
                continue;
            }
            if code_depth > 0 {
                match bytes[i] {
                    b'{' => code_depth += 1,
                    b'}' => code_depth -= 1,
                    _ => {}
                }
            }
            if bytes[i] == b'$' {
                let start = i + 1;
                if start < bytes.len()
                    && (bytes[start].is_ascii_alphabetic() || bytes[start] == b'_')
                {
                    let full_end = (start..bytes.len())
                        .take_while(|&j| {
                            bytes[j].is_ascii_alphanumeric() || matches!(bytes[j], b'_' | b'-')
                        })
                        .last()
                        .map_or(start, |j| j + 1);
                    let use_full_name = code_depth > 0 || i > 0 && bytes[i - 1] == b'<';
                    if use_full_name {
                        let short_end = (start..bytes.len())
                            .take_while(|&j| bytes[j].is_ascii_alphanumeric() || bytes[j] == b'_')
                            .last()
                            .map_or(start, |j| j + 1);
                        if short_end < full_end {
                            let short_name = &pattern[start..short_end];
                            names.retain(|name| name != short_name);
                            names.push(pattern[start..full_end].to_string());
                        }
                        i = full_end;
                    } else {
                        i = start;
                    }
                    continue;
                }
            }
            i += 1;
        }
        names
    }

    /// Extract variables referenced inside regex code interpolations such as
    /// `<{$NO-VOWEL}>`.  Code blocks use Raku's full kebab-case identifier
    /// grammar, unlike the ordinary regex interpolation scan above, whose
    /// conservative prefix behavior preserves live match-time rebinding.
    pub fn regex_code_interpolated_var_names(pattern: &str) -> Vec<String> {
        let bytes = pattern.as_bytes();
        let mut names = Vec::new();
        let mut i = 0;
        while i < bytes.len() {
            if bytes[i] == b'$' {
                let start = i + 1;
                if start < bytes.len()
                    && (bytes[start].is_ascii_alphabetic() || bytes[start] == b'_')
                {
                    let mut j = start;
                    while j < bytes.len()
                        && (bytes[j].is_ascii_alphanumeric() || matches!(bytes[j], b'_' | b'-'))
                    {
                        j += 1;
                    }
                    names.push(pattern[start..j].to_string());
                    i = j;
                    continue;
                }
            }
            i += 1;
        }
        names
    }

    /// The constant-pool index of a call op's *argument source names*. A lexical
    /// that reaches a call as an argument can be written through by an `is rw` /
    /// `is raw` parameter (`cas($x, $old, $new)` is the canonical sink), and that
    /// write is invisible to the name-write op scan — the arg is only ever *read*
    /// by name at the call site. So a local that appears here can go stale behind
    /// the analysis's back and must never be vouched for.
    fn op_arg_sources_idx(op: &OpCode) -> Option<u32> {
        match op {
            OpCode::CallTrir {
                arg_sources_idx, ..
            }
            | OpCode::CallFunc {
                arg_sources_idx, ..
            }
            | OpCode::CallFuncNamed {
                arg_sources_idx, ..
            }
            | OpCode::CallMethod {
                arg_sources_idx, ..
            }
            | OpCode::CallMethodMut {
                arg_sources_idx, ..
            }
            | OpCode::CallOnValue {
                arg_sources_idx, ..
            }
            | OpCode::CallOnCodeVar {
                arg_sources_idx, ..
            } => *arg_sources_idx,
            _ => None,
        }
    }

    /// The constant-pool index of a code-variable read (`&f` as a value, or a
    /// call through a code variable, `&f.()`). The constant holds the SIGIL-LESS
    /// name (`"f"`), but the lexical itself lives under `&f` in `locals`/`env`,
    /// so the free-var scan must re-key it with the sigil before matching.
    pub fn op_code_var_read_const_idx(op: &OpCode) -> Option<u32> {
        match op {
            OpCode::GetCodeVar(idx) | OpCode::GetCodeVarLocal { name_idx: idx, .. } => Some(*idx),
            // `@a >>[&f]>> @b` calls the lexical `&f`.
            OpCode::CallOnCodeVar { name_idx, .. } | OpCode::HyperFuncOp { name_idx, .. } => {
                Some(*name_idx)
            }
            _ => None,
        }
    }

    /// The constant-pool index of a bare call's CALLEE name (`f(...)` in
    /// expression or statement position). At runtime the callee resolves against
    /// the lexical `&f` before the global function registry, so when an
    /// enclosing scope declares `&f` (see `outer_code_var_names`) the call is
    /// really a code-variable read this closure must capture.
    pub fn op_callee_name_const_idx(op: &OpCode) -> Option<u32> {
        match op {
            OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => {
                Some(*name_idx)
            }
            _ => None,
        }
    }

    /// Bare routine names referenced by this body or a nested closure body.
    ///
    /// Closure creation uses this to pin an existing lexical `&name` binding.
    /// In particular, a `use` inside `EVAL` installs exported routines in the
    /// EVAL scope, and a returned closure must retain only the imports its
    /// bytecode can actually call after that scope is restored.
    // Cost: O(1) after the first call on this chunk, which is O(o), o = ops
    // of this chunk and its nested closure chunks.
    pub fn bare_callee_names(&self) -> &[Symbol] {
        self.sub_decl_name_index.bare_callees(|| {
            let mut names = rustc_hash::FxHashSet::default();
            self.collect_bare_callee_names(&mut names);
            let mut names: Vec<Symbol> = names.into_iter().collect();
            names.sort_unstable_by_key(|s| s.id());
            names.into_boxed_slice()
        })
    }

    fn collect_bare_callee_names(&self, names: &mut rustc_hash::FxHashSet<Symbol>) {
        for op in &self.ops {
            if let Some(idx) = Self::op_callee_name_const_idx(op)
                && let Some(ValueView::Str(_)) = self.constants.get(idx as usize).map(Value::view)
                && let name = self.const_sym(idx)
                && !crate::qualified::is_qualified(name)
            {
                names.insert(name);
            }
        }
        for nested in &self.closure_compiled_codes {
            nested.collect_bare_callee_names(names);
        }
    }

    /// The `closure_compiled_codes` indices an op embeds, for the ops that
    /// create closure values (and so snapshot the creating frame's env at that
    /// point). Every op creates at most one, except `WheneverScope`, which
    /// creates its body and each `LAST`/`QUIT` phaser.
    fn op_closure_code_idxs(op: &OpCode) -> impl Iterator<Item = u32> + '_ {
        let (first, phasers): (Option<u32>, &[WheneverPhaser]) = match op {
            OpCode::MakeAnonSub(_, cc, _)
            | OpCode::MakeAnonSubParams(_, cc, _, _, _)
            | OpCode::MakeLambda(_, cc, _)
            | OpCode::MakeBlockClosure(_, cc)
            | OpCode::MakeGather(_, cc, _) => (*cc, &[]),
            OpCode::WheneverScope {
                body_cc_idx,
                phasers,
                ..
            } => (Some(*body_cc_idx), phasers),
            _ => (None, &[]),
        };
        first
            .into_iter()
            .chain(phasers.iter().map(|phaser| phaser.cc_idx))
    }

    /// Names this code declares itself: `my` declarations (`SetVarDynamic`)
    /// and `for`-loop parameters (`ForLoop`). A lazily-forced `gather` body
    /// uses this to keep its OWN declarations out of the pull-site env merge —
    /// a body loop var that shadows a consumer-scope lexical of the same name
    /// (`for f() -> $a { ... }` pulling a gather whose body also loops `-> $a`)
    /// must not clobber the consumer's binding. Mirrors the scan in
    /// `CompiledFunction::compute_declared_locals`.
    // Cost: O(1) once built; the build is O(n), n = ops of this code.
    pub fn self_declared_names(&self) -> std::sync::Arc<rustc_hash::FxHashSet<Symbol>> {
        std::sync::Arc::clone(
            self.self_declared_names_memo
                .get_or_init(|| std::sync::Arc::new(self.scan_self_declared_names())),
        )
    }

    /// [`Self::self_declared_names`]' scan.
    // Cost: O(n), n = ops of this code.
    fn scan_self_declared_names(&self) -> rustc_hash::FxHashSet<Symbol> {
        let mut declared: rustc_hash::FxHashSet<Symbol> = rustc_hash::FxHashSet::default();
        for op in &self.ops {
            match op {
                OpCode::SetVarDynamic { name_idx, .. } => {
                    if let Some(ValueView::Str(name)) =
                        self.constants.get(*name_idx as usize).map(Value::view)
                    {
                        declared.insert(Symbol::intern(&name));
                    }
                }
                OpCode::ForLoop(spec) => {
                    if let Some(idx) = spec.param_idx
                        && let Some(ValueView::Str(name)) =
                            self.constants.get(idx as usize).map(Value::view)
                    {
                        declared.insert(Symbol::intern(&name));
                    }
                    for name in &spec.multi_param_names {
                        declared.insert(Symbol::intern(name));
                    }
                }
                _ => {}
            }
        }
        declared
    }

    /// Whether a closure nested anywhere below this code, reached only through
    /// closures that do not themselves escape, escapes and captures `sym`.
    // Cost: O(c * f), c = closures in this subtree, f = their free variables;
    // compile time only.
    pub fn captured_by_escaping_descendant(&self, sym: Symbol) -> bool {
        self.closure_compiled_codes
            .iter()
            .enumerate()
            .any(|(i, child)| {
                child.free_var_syms.contains(&sym)
                    && (self.closure_escapes.get(i).copied().unwrap_or(false)
                        || child.captured_by_escaping_descendant(sym))
            })
    }

    /// Force the capture of each enclosing variable that an op names outside
    /// the nested blocks whose own declaration has that name. The block's
    /// local is in `locals`, so [`Self::compute_free_vars`] alone would take
    /// `$x++`, `@x.push(...)` or `bump($x)` after `{ my $x }` for a use of that
    /// local, and the write would never reach the enclosing variable.
    // Cost: O(1) for a chunk without such a block; else O(p * r), p = ops,
    // r = `block_shadow_ranges`.
    fn force_shadowed_outer_captures(&mut self) {
        let ranges = std::mem::take(&mut self.block_shadow_ranges);
        if ranges.is_empty() {
            return;
        }
        let mut reads: Vec<Symbol> = Vec::new();
        let mut writes: Vec<Symbol> = Vec::new();
        for (pos, op) in self.ops.iter().enumerate() {
            let pos = pos as u32;
            // The variable `name` spells here is the enclosing frame's.
            let outer = |name: &str| {
                let sym = Symbol::intern(name);
                let mut declared = ranges.iter().filter(|r| r.0 == sym).peekable();
                (declared.peek().is_some()
                    && !declared.any(|&(_, start, end)| (start..end).contains(&pos)))
                .then_some(sym)
            };
            let named = |idx: Option<u32>| match self.constants.get(idx? as usize)?.view() {
                ValueView::Str(name) => outer(name.as_str()),
                _ => None,
            };
            reads.extend(named(Self::op_name_const_idx(op)));
            writes.extend(named(self.op_name_write_const_idx(op)));
            writes.extend(named(self.op_container_mutate_const_idx(op)));
            // A callee can write its caller's variable through an `is rw`
            // parameter or invocant.
            if let OpCode::CallMethodMut {
                target_name_idx, ..
            } = op
            {
                writes.extend(named(Some(*target_name_idx)));
            }
            if let Some(idx) = Self::op_arg_sources_idx(op)
                && let Some(ValueView::Array(items, ..)) =
                    self.constants.get(idx as usize).map(Value::view)
            {
                for item in items.iter() {
                    let name = arg_descriptor::arg_source_variable(item);
                    writes.extend(name.and_then(|name| outer(&name)));
                }
            }
        }
        for sym in reads.iter().chain(&writes) {
            if !self.forced_free_var_syms.contains(sym) {
                self.forced_free_var_syms.push(*sym);
            }
        }
        for sym in writes {
            if !self.forced_free_var_writes.contains(&sym) {
                self.forced_free_var_writes.push(sym);
            }
        }
    }

    pub fn compute_free_vars(&mut self) {
        let own: std::collections::HashSet<&str> = self.locals.iter().map(|s| s.as_str()).collect();
        let mut free: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        // Free variables this code (or a nested closure) *writes*.
        let mut free_writes: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        // Own locals that are mutated *after* declaration within this code
        // (reassigned, or inc/dec by name). Both a `my $x = e` declaration and a
        // plain `$x = e` reassignment compile to `SetLocal(slot)`; the ONLY
        // distinguisher is a preceding `MarkVarDeclContext` (declaration). A
        // `SetLocal` without a pending decl marker is a mutation.
        let mut self_mutated: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        // Free `@`/`%` containers mutated in place (push/append/element-assign).
        let mut free_container_writes: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        // OWN `@`/`%` containers mutated in place. A container write is not a
        // name-write, so `self_mutated` never sees it — but it still makes a
        // closure's by-value capture go stale (a `BagHash` element-assign
        // copy-on-writes, so the captured Gc stops tracking the local). Tracked
        // separately so `authoritative_free_vars` can refuse to vouch for them.
        let mut own_container_writes: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        // Own locals that reach a call as an argument, and so may be written
        // through an `is rw` / `is raw` parameter (`cas($x, ...)`). See
        // `op_arg_sources_idx`.
        let mut own_call_arg_sources: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        // The same, for names this code does NOT declare (captured scalars), here
        // and in every closure nested in it. See `free_var_call_arg_syms`.
        let mut free_call_arg_syms: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        // Bare names read via `$OUTER::` (order-preserving, de-duplicated).
        let mut outer_ref_names: Vec<String> = Vec::new();
        // Own locals captured by a closure created since the last store/decl
        // marker — i.e. by the initializer currently being evaluated. Consumed by
        // the store that ends it (see the self-capture rule below).
        let mut captured_in_decl: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        // Own locals whose declaration's own initializer captured them.
        let mut self_capture_decl: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        // `(closure code index, own local)` for each capture recorded in
        // `captured_in_decl`, and the ones a store turned into self-captures:
        // they become the closures' `captures_own_declaration`.
        let mut captured_in_decl_closures: Vec<(u32, Symbol)> = Vec::new();
        let mut self_capture_closures: Vec<(u32, Symbol)> = Vec::new();
        let mut pending_decl = false;
        for (pos, op) in self.ops.iter().enumerate() {
            // `S///` / `s///` / `tr///` work on the implicit topic without
            // naming it, so they reference `$_` exactly as an explicit `$_`
            // does. Unrecorded, a closure such as `{ S{$^a} = 'X' }` -- whose
            // placeholder leaves the OUTER `$_` its topic -- read whatever `$_`
            // the frame that finally ran it had instead: a lazy `.map` reified
            // inside `is-deeply` substituted into the callee's `$_` (roast
            // S05-substitution/subst.t 189-192).
            if matches!(
                op,
                OpCode::NonDestructiveSubst { .. }
                    | OpCode::Subst { .. }
                    | OpCode::Transliterate { .. }
            ) && !own.contains("_")
            {
                free.insert(crate::sym!("_"));
            }
            // Read+write free-var set (names referenced from an enclosing scope).
            if let Some(idx) = Self::op_name_const_idx(op)
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
                && !own.contains(name.as_str())
            {
                free.insert(Symbol::intern(&name));
            }
            // A code-variable read (`&x1` as a value, `&x1.()`): the op's constant
            // is the sigil-less name, but the lexical lives under `&x1`. Without
            // this, a closure that captures a `&`-sigiled parameter never records
            // it as a free variable — `&x1` is a plain user lexical, so the
            // capture filter drops it and every read silently resolves through the
            // CALLING frame's env instead (lexical scoping degrading into dynamic
            // scoping). The closure looks right while it fires from its creator's
            // own frame — the chains agree — and breaks the first time a sibling
            // frame with same-named parameters invokes it (roast
            // integration/man-or-boy.t). Non-lexical forms (`&!attr`, `&?ROUTINE`,
            // `&*dyn`, package-qualified and operator names) keep resolving
            // against the live env by design.
            //
            // Gated on `outer_code_var_names` — the same "declared by this point
            // in source order" table the bare-call-name branch below already
            // requires — so a `&name` referenced BEFORE its own `my &name = ...`
            // declaration has compiled is deliberately left OUT of `free_var_syms`
            // (forward-captured-code-var-snapshot fix). CBOR::Simple's
            // mutually-ordered decoders rely on this: `my &decode-array = { ...
            // &decode... }; ...; my &decode = {...};` — `decode-array`'s closure
            // literal is created (and its free vars baked) before `&decode` is
            // even declared, so unconditionally capturing `&decode` here would
            // freeze its pre-declaration local slot (still Nil at that point)
            // into `decode-array`'s closure forever. Leaving a genuine forward
            // reference out of `free_var_syms` instead lets `GetCodeVar`'s
            // `resolve_code_var` fall through to the live env-chain lookup at
            // CALL time — by which point the enclosing `my &decode = ...` has
            // run — exactly like a bare call `decode(...)` in the same forward
            // position already resolves (that path was never gated on eager
            // capture in the first place). A capture that IS available at this
            // point (a `&`-sigiled parameter, or an already-declared `my &f`)
            // is unaffected: `outer_code_var_names` is populated from every
            // enclosing scope's `&`-locals up to and including its own
            // parameters (declared before the body starts compiling), so
            // man-or-boy.t's captured `&x1` parameter is still recognized here.
            if let Some(idx) = Self::op_code_var_read_const_idx(op)
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
                // An operator-named lexical (`&infix:<cmp>`, a parameter or a
                // `my &infix:<cmp>`) is captured like any other `&name`; the
                // `outer_code_var_names` gate below keeps it to a binding
                // that is really declared in an enclosing scope (#16967).
                && (!name.contains(':')
                    || (!crate::qualified::is_qualified_str(name.as_str())
                        && (name.starts_with("infix:<")
                            || name.starts_with("prefix:<")
                            || name.starts_with("postfix:<"))))
            {
                let key = format!("&{}", name.as_str());
                if crate::env::is_plain_user_lexical(&key)
                    && !own.contains(key.as_str())
                    && self.outer_code_var_names.contains(&key)
                {
                    free.insert(Symbol::intern(&key));
                }
            }
            // A bare call `x1(...)` records the read of `&x1` only as the call
            // opcode's callee name. Registering every called name would bloat
            // `free_var_syms` with `&say` etc. on every closure, so only callees
            // matching a `&`-sigiled lexical declared in an enclosing scope
            // (`outer_code_var_names`, threaded down at compile time) count as
            // code-variable reads.
            if !self.outer_code_var_names.is_empty()
                && let Some(idx) = Self::op_callee_name_const_idx(op)
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
            {
                let key = format!("&{}", name.as_str());
                if self.outer_code_var_names.contains(&key) && !own.contains(key.as_str()) {
                    free.insert(Symbol::intern(&key));
                }
            }
            // Own locals reaching a call as arguments: an `is rw` parameter can
            // write straight back into them without any name-write op here.
            if let Some(idx) = Self::op_arg_sources_idx(op)
                && let Some(ValueView::Array(items, ..)) =
                    self.constants.get(idx as usize).map(Value::view)
            {
                for item in items.iter() {
                    let name = arg_descriptor::arg_source_variable(item);
                    // `&`-sigiled arguments are exempt from the rw-arg-sink rule:
                    // Raku rejects `is rw` on a non-scalar parameter ("Can only
                    // use 'is rw' on a scalar ('$' sigil) parameter"), so a code
                    // variable handed to a call cannot be rebound through one.
                    // Without the exemption, a routine that both captures its
                    // `&`-params in a closure and forwards them to calls (the
                    // man-or-boy `A`) could never vouch for them. A direct
                    // `&f = ...` rebind is a name-write and is still caught; an
                    // `is raw` param rebinding a passed `&`-arg remains a known
                    // gap of this analysis.
                    if let Some(name) = name
                        && !name.starts_with('&')
                    {
                        if own.contains(name.as_str()) {
                            own_call_arg_sources.insert(Symbol::intern(&name));
                        } else if crate::env::is_plain_user_lexical(&name)
                            && !name.starts_with(['@', '%'])
                        {
                            // A captured scalar: the creating frame decides
                            // whether it needs a cell (see below).
                            free_call_arg_syms.insert(Symbol::intern(&name));
                        }
                    }
                }
            }
            // A method called on a captured plain scalar (`$x.m`) may write
            // straight into the variable's container (`method m(\\SELF:) {
            // nqp::assign(SELF, ...) }`, an `is rw` invocant): no name-write op
            // shows it, exactly as for an `is rw` call argument, so the receiver
            // counts as a possible write too (Object::Delayed's trampoline,
            // resolved by a `start` block that only calls a method on it).
            if let OpCode::CallMethodMut {
                target_name_idx, ..
            } = op
                && let Some(ValueView::Str(name)) = self
                    .constants
                    .get(*target_name_idx as usize)
                    .map(Value::view)
                && !own.contains(name.as_str())
                && crate::env::is_plain_user_lexical(name.as_str())
                && !name.starts_with(['@', '%', '&'])
            {
                free_call_arg_syms.insert(Symbol::intern(name.as_str()));
            }
            // Own-container in-place mutation: not a name-write, so `self_mutated`
            // misses it, but it still invalidates a closure's by-value capture.
            if let Some(idx) = self.op_container_mutate_const_idx(op)
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
                && own.contains(name.as_str())
            {
                own_container_writes.insert(Symbol::intern(&name));
            }
            // Free-var container in-place mutation (push/append/element-assign):
            // NOT a name-write, so tracked separately for cell boxing.
            if let Some(idx) = self.op_container_mutate_const_idx(op)
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
                && (name.starts_with('@') || name.starts_with('%'))
                && !own.contains(name.as_str())
            {
                free_container_writes.insert(Symbol::intern(&name));
                // A container mutated ONLY via element-assign (`%h{$k} = v`,
                // `@a[$i] = v`) must ALSO be captured as a free variable, exactly
                // like one mutated via a method (`%h.push`, already a name-read op).
                // Otherwise the closure never carries the container, so a wrapper's
                // hash element-assign is lost on return (its copy-on-write result is
                // neither shared with the caller nor persisted for writeback). An
                // array happened to survive via shared in-place mutation, but a hash
                // element-assign copy-on-writes and needs the capture + writeback.
                free.insert(Symbol::intern(&name));
            }
            // Name-based writes: either a free-var write or an own-local mutation.
            let written = self
                .op_name_write_const_idx(op)
                .and_then(
                    |idx| match self.constants.get(idx as usize).map(Value::view) {
                        Some(ValueView::Str(name)) => Some(name.to_string()),
                        _ => None,
                    },
                )
                .or_else(|| self.smartmatch_writeback_name(pos, op));
            if let Some(name) = written {
                if own.contains(name.as_str()) {
                    self_mutated.insert(Symbol::intern(&name));
                } else if self.expr_declared_syms.contains(&Symbol::intern(&name)) {
                    // An expression-position `my` THIS body declares
                    // (`if (my $d = ...)`) stores env-only under the bare name;
                    // that store is the declaration's own binding, not a write
                    // to an enclosing lexical. Recording it as a free-var write
                    // made the call-site writeback drain copy the callee's `$d`
                    // over a same-named CALLER lexical (Text::CSV's `csv()`
                    // clobbering the caller's `$file`).
                } else if !Self::is_attribute_accessor_name(&name) {
                    // Attribute accessors (`$.count++` → name `.count`, `$!x`, the
                    // `@.`/`@!`/`%.`/`%!` forms) resolve via `self`, NOT the
                    // enclosing lexical env, so they must not count as free-var
                    // writes — else the redispatch writeback mis-propagates the
                    // attribute name as a caller var (#3658). Dynamic vars (`$*x`)
                    // and special twigils stay in `free_var_writes` deliberately:
                    // they still need the writeback gate (reduce-time dynamic-var
                    // scoping in grammar actions, t/grammar-reduce-time-dynvar.t),
                    // so they are NOT excluded here.
                    free_writes.insert(Symbol::intern(&name));
                }
            }
            // `$OUTER::x` reads the enclosing lexical scope's binding of `x`.
            // OUTER:: is a *lexical* construct, so the enclosing binding must be
            // captured into this closure's env (`get_outer_var` resolves it there
            // once the defining block has exited). The op scan above does not treat
            // `GetOuterVar` as a name-read, so register the bare name here. (CALLER::
            // is dynamic-scope — resolved against the live call stack — so it is
            // deliberately NOT captured.)
            // `GetCallerOuterVar` (an immediate-block `CALLER::` that resolves
            // lexically) reads the same enclosing binding via `get_outer_var`, so
            // it must snapshot it into the closure env exactly like `GetOuterVar`.
            if let OpCode::GetOuterVar { name_idx, .. } | OpCode::GetCallerOuterVar { name_idx, .. } =
                op
                && let Some(name) = self
                    .constants
                    .get(*name_idx as usize)
                    .and_then(|v| v.as_str())
            {
                if !outer_ref_names.iter().any(|n| n == name) {
                    outer_ref_names.push(name.to_string());
                }
                if !own.contains(name) {
                    free.insert(Symbol::intern(name));
                }
            }
            // `$::($name)::x` is the same lexical read, with the target name known
            // only at run time — so, unlike the `GetOuterVar` case above, there is
            // no single name to snapshot. Claim every name the site's baked scope
            // chain declares, which is exactly the set the deref could resolve to.
            // Without this the enclosing binding is never snapshotted and
            // `get_outer_var` falls through to the runtime scope stack, which inside
            // a stored closure holds the CALLER's blocks — dynamic scope, and a
            // different answer than the literal spelling gives.
            //
            // Only `outer_ref_names` is claimed, not `free`: a symbolic deref sets
            // the reflective-access flag, which already makes `capture_closure_env`
            // fall back to a whole-env `clone_env`, so every enclosing name is in the
            // captured env regardless. Adding them to `free` would buy nothing and
            // would freeze snapshots of names the body never reads.
            if let OpCode::SymbolicDeref { scopes_idx, .. } = op
                && let Some(chain) = self.lex_scopes.get(*scopes_idx as usize)
            {
                for name in chain.declared_names() {
                    if !outer_ref_names.iter().any(|n| n == name) {
                        outer_ref_names.push(name.to_string());
                    }
                }
            }
            // A declaration's `SetVarDynamic` is emitted before its initializer,
            // so it opens that initializer's window: a closure created by an
            // EARLIER statement (`throws-like { Int = 5 }, ...; constant Int =
            // 5`) is not this declaration's self-capture.
            if matches!(op, OpCode::SetVarDynamic { .. }) {
                captured_in_decl.clear();
                captured_in_decl_closures.clear();
            }
            // Self-capturing declaration: `my $f = -> $n { ... $f($n-1) ... }`.
            // The initializer's closure-creation op snapshots the env BEFORE the
            // declaration's store runs, so the closure captures `$f` while it is
            // still unset. `pending_decl` cannot see this — it only separates
            // `my $x = e` from `$x = e`, and both are "declarations" here. Treat
            // the store as a mutation *from the closure's point of view*, which is
            // what earns the local a shared cell (`captured_mutated` → the escape
            // analysis then puts it in `needs_cell`, since an assigned closure
            // escapes). The window is deliberately narrow: only closures created
            // by the initializer that this very store completes.
            for cc_idx in Self::op_closure_code_idxs(op) {
                let Some(nested) = self.closure_compiled_codes.get(cc_idx as usize) else {
                    continue;
                };
                for sym in &nested.free_var_syms {
                    if sym.with_str(|s| own.contains(s)) {
                        captured_in_decl.insert(*sym);
                        captured_in_decl_closures.push((cc_idx, *sym));
                    }
                }
            }
            let store_slot = match op {
                OpCode::SetLocal(slot)
                | OpCode::SetLocalRaw(slot)
                | OpCode::AssignExprLocal(slot)
                | OpCode::ConcatAssignLocal(slot, _)
                // A fused `:=` (ADR-9291 D3) stores its target like the
                // `SetLocal` it replaces.
                | OpCode::BindLocalScalar { target: slot, .. }
                | OpCode::BindLocalAggregate { target: slot, .. }
                | OpCode::BindLocalValue { target: slot, .. } => Some(*slot),
                OpCode::SetLocalDecl { slot, .. } => Some(*slot),
                _ => None,
            };
            if let Some(slot) = store_slot {
                if (matches!(op, OpCode::SetLocalDecl { .. }) || pending_decl)
                    && let Some(name) = self.locals.get(slot as usize)
                {
                    let sym = Symbol::intern(name);
                    if captured_in_decl.contains(&sym) {
                        self_mutated.insert(sym);
                        self_capture_decl.insert(sym);
                        self_capture_closures
                            .extend(captured_in_decl_closures.iter().filter(|(_, s)| *s == sym));
                    }
                }
                // The store ends this initializer: later closures belong to the
                // next one.
                captured_in_decl.clear();
                captured_in_decl_closures.clear();
            }
            match op {
                OpCode::MarkVarDeclContext => pending_decl = true,
                OpCode::SetLocal(slot)
                | OpCode::BindLocalScalar { target: slot, .. }
                | OpCode::BindLocalAggregate { target: slot, .. }
                | OpCode::BindLocalValue { target: slot, .. } => {
                    if !pending_decl && let Some(name) = self.locals.get(*slot as usize) {
                        // Reassignment of an own local (declaration consumes the
                        // pending marker instead).
                        self_mutated.insert(Symbol::intern(name));
                    }
                    pending_decl = false;
                }
                // The fused declaration (ADR-0006 §2.3) carries the marker with
                // it, so it is a declaration, never a reassignment.
                OpCode::SetLocalDecl { .. } => pending_decl = false,
                // `$x ~= ...` is a reassignment of an own local, exactly like
                // the `SetLocal` it replaces (it never declares one).
                OpCode::ConcatAssignLocal(slot, _) | OpCode::AssignExprLocal(slot) => {
                    if let Some(name) = self.locals.get(*slot as usize) {
                        self_mutated.insert(Symbol::intern(name));
                    }
                    pending_decl = false;
                }
                _ => {}
            }
        }
        // An atomic op's target is written through a `__mutsu_*_var("name", …)`
        // call, which the op scan above cannot see as a write. Fold those names
        // in explicitly (see `atomic_target_syms`).
        // A sigilless parameter can share its canonical runtime key with an
        // enclosing scalar (`my $args; -> |args { $args = args }`). The op scan
        // above normally excludes names present in `own`, but the compiler has
        // retained the source-level namespace distinction for this shape. Keep
        // the enclosing scalar in the capture set and in the write set.
        for sym in &self.forced_free_var_syms {
            free.insert(*sym);
        }
        for sym in &self.forced_free_var_writes {
            free.insert(*sym);
            free_writes.insert(*sym);
            // An element store or a `.push` after `{ my @l }` was taken above
            // for one of the block's own container.
            if sym.with_str(|s| s.starts_with(['@', '%'])) {
                free_container_writes.insert(*sym);
            }
        }
        for sym in &self.atomic_target_syms {
            if sym.with_str(|s| own.contains(s)) {
                self_mutated.insert(*sym);
            } else {
                free.insert(*sym);
                free_writes.insert(*sym);
            }
        }
        // A by-name writer -- `nqp::bindlex*` (or a write through a
        // `getlexref_*` reference), `EVAL`, a symbolic store -- writes a
        // lexical of this frame by a runtime name, so no name-write op shows
        // which one: every plain scalar this frame declares may change, and a
        // closure capturing one must share its cell (#12753).
        if self.writes_lexical_by_name() {
            for name in &self.locals {
                if crate::env::is_plain_user_lexical(name)
                    && !name.starts_with(['@', '%', '&', '$'])
                {
                    self_mutated.insert(Symbol::intern(name));
                }
            }
        }
        // Regex literals interpolate lexical variables at match time (`/<$r>/`,
        // `/$x/`, `/<&rule>/`). Those reads happen inside the regex engine, not via
        // a name-const op, so the op scan above misses them. A closure that stores
        // such a regex (e.g. `-> $r { * ~~ /<$r>/ }`) must still capture `$r`, so
        // scan every regex constant for sigil'd variable references and treat them
        // as free vars (unless this body declares them).
        //
        // A name that IS one of `own`'s locals is an own capture instead: the
        // regex literal (loaded via `OpCode::LoadRegexClosure`, see
        // `regex_literal_closure_captures`) closes over the name out of THIS
        // frame's own locals rather than a parent's. Track those separately
        // (`regex_captured_own`) so, once `self_mutated` is fully known below,
        // we can compute which own regex-captured names are also mutated after
        // the regex is constructed — those need a shared cell (bug 1 of
        // `todo/tickets/stored-regex-loses-its-defining-scope-lexicals.md`).
        let mut regex_captured_own: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        for c in &self.constants {
            let pattern = match c.view() {
                ValueView::Regex(s) => Some(s.clone()),
                ValueView::RegexWithAdverbs(a) => Some(a.pattern.clone()),
                _ => None,
            };
            // The regex's own code may write a scalar while it matches, which
            // no op of this chunk shows: count it as mutated so a closure
            // capturing it (the regex's `"..."` thunk) shares its cell
            // (#18630).
            if let Some(tree) = c.regex_source_tree() {
                for sym in regex_code_writes::regex_code_scalar_names(tree) {
                    if sym.with_str(|s| own.contains(s)) {
                        self_mutated.insert(sym);
                    } else {
                        free.insert(sym);
                        free_writes.insert(sym);
                    }
                }
            }
            if let Some(pattern) = pattern {
                // Kebab-case names are captured under their full spelling too
                // (`regex_literal_closure_captures`), so they need the same
                // shared cell once written after the literal is built.
                let kebab = Self::regex_kebab_var_names(&pattern);
                for name in Self::regex_closure_var_names(&pattern)
                    .into_iter()
                    .chain(kebab)
                {
                    if own.contains(name.as_str()) {
                        regex_captured_own.insert(Symbol::intern(&name));
                    } else {
                        free.insert(Symbol::intern(&name));
                    }
                }
            }
        }
        // The code variables a regex literal's code calls (`{ v() }` under a
        // `my &v`) are named by the capture list only.
        for op in &self.ops {
            if let OpCode::LoadRegexClosure { captures, .. } = op {
                for (sym, slot) in captures.iter() {
                    if *slot == LEXSUB_BINDING || !sym.with_str(|s| s.starts_with('&')) {
                        continue;
                    }
                    if sym.with_str(|s| own.contains(s)) {
                        regex_captured_own.insert(*sym);
                    } else {
                        free.insert(*sym);
                    }
                }
            }
        }
        // Rebinds of a free variable (#9307): our own by-name `:=` targets that
        // are not ours, plus every nested closure's, bubble up to the chunk
        // that declares the name, which records the name's slots as rebound
        // (see `free_var_rebinds`).
        // The own names a nested closure rebinds (see the container lane of
        // `needs_cell_captured_containers` below).
        let nested_rebound_own: Vec<Symbol> = self
            .closure_compiled_codes
            .iter()
            .flat_map(|n| n.free_var_rebinds.iter())
            .filter(|sym| sym.with_str(|s| own.contains(s)))
            .copied()
            .collect();
        let mut free_rebinds: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        let mut own_rebinds: Vec<Symbol> = Vec::new();
        for sym in self.rebound_free_names.iter().chain(
            self.closure_compiled_codes
                .iter()
                .flat_map(|n| n.free_var_rebinds.iter()),
        ) {
            if sym.with_str(|s| own.contains(s)) {
                own_rebinds.push(*sym);
            } else {
                free_rebinds.insert(*sym);
            }
        }
        // A class body declared here runs its statements as chunks of their
        // own when the class is declared, in this code's frame. The outer
        // lexicals they name are free variables of this code, so a named sub
        // that declares `my class K { $log ~= 'x' }` captures `$log` (and its
        // cell) like any other free variable it writes (ADR-12529 §3, slice
        // 35). Without this the chunk reached `$log` by name through the
        // caller chain, and only the sub's return merge carried the write.
        for chunk in self.type_body_chunk_codes() {
            for sym in &chunk.free_var_syms {
                if !sym.with_str(|s| own.contains(s)) {
                    free.insert(*sym);
                }
            }
            for sym in &chunk.free_var_writes {
                if !sym.with_str(|s| own.contains(s)) {
                    free_writes.insert(*sym);
                }
            }
        }
        // Fold nested closures: their free vars are ours unless we declare them;
        // their free-var *writes* of one of our locals make that local mutated.
        for nested in &self.closure_compiled_codes {
            for sym in &nested.free_var_syms {
                if !sym.with_str(|s| own.contains(s)) {
                    free.insert(*sym);
                }
            }
            for sym in &nested.free_var_writes {
                if sym.with_str(|s| own.contains(s)) {
                    self_mutated.insert(*sym);
                } else {
                    free_writes.insert(*sym);
                }
            }
            // A nested closure's call arguments that this code does not declare
            // keep bubbling toward the frame that does. The ones it does declare
            // are judged per closure in the escape loop below.
            for sym in &nested.free_var_call_arg_syms {
                if !sym.with_str(|s| own.contains(s)) {
                    free_call_arg_syms.insert(*sym);
                }
            }
            // A nested closure that mutates an outer container in place keeps that
            // container free here unless we own it (it stays a container-write
            // contribution either way — own ones are handled by the cell at decl).
            for sym in &nested.free_var_container_writes {
                if sym.with_str(|s| own.contains(s)) {
                    own_container_writes.insert(*sym);
                } else {
                    free_container_writes.insert(*sym);
                }
            }
            // Bubble rw-arg-sink targets (`cas` et al.) up as a DEDICATED side
            // channel — deliberately NOT folded into `free`/`free_writes`
            // above, since that would change this closure's own
            // capture/cell-promotion classification for the name (see
            // `rw_arg_env_sync_syms`'s doc comment). A name that is one of
            // the nested closure's own locals stops here (it does not belong
            // to an outer frame); everything else continues bubbling until it
            // reaches the frame that owns the local.
            for sym in &nested.rw_arg_env_sync_syms {
                if !sym.with_str(|s| nested.locals.iter().any(|l| l == s)) {
                    self.rw_arg_env_sync_syms.insert(*sym);
                }
            }
        }
        // Fold directly-nested registered routines' (named subs, and class /
        // role method bodies) free variables into `free` the same way a nested
        // closure's `free_var_syms` was just folded above -- see
        // `nested_routine_free_reads`'s doc comment. Such a routine has no
        // runtime closure-creation op, so without this fold a variable
        // referenced ONLY from inside its body never lands in this code's own
        // capture set, and is silently absent from the closure env snapshotted
        // when this code is later invoked as a Callable value. Deliberately
        // does NOT touch `self_mutated`/`free_writes` here: nested-routine
        // write tracking (mutation -> shared-cell boxing) is already handled by
        // the separate `named_sub_captures` channel below, and by the method
        // body's `container_ref_capture_syms` boxing for a method body.
        for syms in &self.nested_routine_free_reads {
            for sym in syms {
                if !sym.with_str(|s| own.contains(s)) {
                    free.insert(*sym);
                }
            }
        }
        // `self_mutated` is fully known now (nothing below this point adds to
        // it — the loops that follow only read it). An own local interpolated
        // into one of our own regex constants AND mutated after declaration
        // needs a shared cell so the stored regex observes later writes
        // (raku-verified: `my $x = 1; my $re = rx/ abc <?{ $x == 2 }> /; $x =
        // 2; "abc" ~~ $re` matches). Purely additive — does not touch `free`,
        // `free_var_writes`, `captured_mutated`, or `needs_cell_locals`.
        let needs_cell_regex: std::collections::HashSet<Symbol> = regex_captured_own
            .iter()
            .filter(|sym| self_mutated.contains(*sym))
            .copied()
            .collect();
        // Own locals captured by a nested closure AND mutated -> must be boxed
        // into a shared container at capture time. `captured_mutated` drives the
        // loop (path A) boxing and the VM's capture filter. `needs_cell` is the
        // escape-analysis subset: captured-and-mutated locals closed over by at
        // least one child closure whose value ESCAPES the frame
        // (`closure_escapes[i]` — stored/returned/bound, not immediately
        // invoked). This replaces the old `>=2 distinct sibling closures` proxy.
        let mut captured_mutated: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        let mut needs_cell: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        // The slots behind `needs_cell`'s names, as each closure resolved them
        // (ADR-21433 D1 intersects them with `var_reflected_slots`).
        let mut needs_cell_slots: std::collections::HashSet<u32> = std::collections::HashSet::new();
        // Free vars that must be cells in an ancestor (escape bubbling up through
        // this frame's NON-escaping closures — see `needs_cell_free_vars`).
        let mut needs_cell_free: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        // Every own local an ESCAPING child closure captures, mutated or not.
        // The vouch computed at the end of this function is subtracted from it to
        // produce `needs_cell_unvouched_locals` — see that field's doc comment.
        let mut escaping_captured_own: std::collections::HashSet<Symbol> =
            std::collections::HashSet::new();
        for (i, nested) in self.closure_compiled_codes.iter().enumerate() {
            let escapes = self.closure_escapes.get(i).copied().unwrap_or(false);
            for (fv_i, sym) in nested.free_var_syms.iter().enumerate() {
                // A name that closure declares in EXPRESSION position is its own
                // binding, however the env-only store spells it, so it must not
                // earn OUR same-named local a shared cell — an unrelated later
                // `my Pair $p` then found the cell instead of its own fresh
                // binding (roast S02-types/pair.t #181). The name stays a free
                // var, but its store no longer writes through to any cell we
                // hand it: the two `SetGlobal` write-through sites
                // (`vm_exec_dispatch.rs`, `vm_env_helpers.rs`) consult this
                // same `expr_declared_syms` set at runtime and skip the
                // write-through for a fresh binding. The one deliberate
                // exception is the synthesized `WhateverCode` "promoted"
                // declaration, which is excluded from `expr_declared_syms` on
                // purpose because it lexically belongs to the enclosing block
                // and therefore MUST write through (roast
                // S02-types/whatever.t #45). See `expr_declared_syms`.
                if nested.expr_declared_syms.contains(sym) {
                    continue;
                }
                let is_own = sym.with_str(|s| own.contains(s));
                // Our same-named local that was NOT yet declared where the
                // closure was created (`free_var_parent_slots` baked `None`:
                // a later sibling block's `constant Int`, `my $b`, ...) is a
                // different lexical from the one the closure names, so the
                // closure's escape must not promote it to a cell -- the cell
                // would then catch the closure's writes (`{ Int = 5 }` stored
                // into it instead of dying). Unbaked chunks keep the old
                // name-only answer.
                // A self-capturing declaration's closure is emitted inside the
                // declaration's own initializer, before the declaration binds its
                // slot, so the bake is `None` there too -- but the name it
                // captures IS that declaration (the self-capture scan above
                // matched it against this very store), not a later sibling.
                let self_captured = self_capture_decl.contains(sym);
                let declared_at_emit = self_captured
                    || nested
                        .free_var_parent_slots
                        .get(fv_i)
                        .is_none_or(Option::is_some);
                // A non-escaping closure (a `xx` thunk, a call-argument block)
                // that holds an escaping closure capturing the name hands the
                // capture on: the escape happens one level down, but the owner
                // is still this frame (ADR-16595 rule 1).
                if is_own
                    && declared_at_emit
                    && (escapes || nested.captured_by_escaping_descendant(*sym))
                {
                    escaping_captured_own.insert(*sym);
                }
                if is_own && self_mutated.contains(sym) {
                    captured_mutated.insert(*sym);
                    // A self-capturing declaration (`my $t = $s.tap({ $t.close
                    // })`) needs the cell even when its closure is only a call
                    // argument: the closure can only observe `$t` after the
                    // store it was created before, and a callee that keeps it
                    // (a tap, a scheduler, another thread) calls it later, so
                    // the "a call argument is invoked immediately" premise of
                    // the escape analysis does not hold for it (#9493).
                    // Every closure that writes the capture gets the cell, not
                    // only an escaping one: the write reaches this frame
                    // through the cell, never through a copy-back when the
                    // closure returns (ADR-12529 §3, slice 42). A sigilless
                    // binding (`\target`) is an alias of its argument's
                    // container, which the write already reaches; a cell would
                    // cut the alias (roast S32-hash/multislice-6e.t).
                    let sigilless = sym.with_str(|s| s.starts_with('\\'));
                    if declared_at_emit && (escapes || self_captured || !sigilless) {
                        needs_cell.insert(*sym);
                        if let Some(Some(slot)) = nested.free_var_parent_slots.get(fv_i) {
                            needs_cell_slots.insert(*slot);
                        }
                    }
                }
                // An escaping closure that hands a captured scalar to a call: the
                // parameter may be `is rw` / `is raw`, which writes straight into
                // the caller's variable, and no name-write op shows it. So the
                // capture counts as mutated, and must be a shared cell. Without
                // one the closure's rw binding boxes a cell of its own over a
                // by-value snapshot -- invisible to this frame, and to a sibling
                // thread, which is where `start { bump($n) }` lost its updates
                // (#12042). A closure that does not escape is run inside this
                // frame's own call chain, whose writeback already reaches the
                // slot, so it keeps the cheap by-value capture.
                if escapes && nested.free_var_call_arg_syms.contains(sym) {
                    if is_own {
                        if declared_at_emit {
                            captured_mutated.insert(*sym);
                            needs_cell.insert(*sym);
                        }
                    } else {
                        needs_cell_free.insert(*sym);
                    }
                }
                // An escaping child closure that captures-and-mutates a var which
                // is NOT our local: that var needs a cell in the ancestor that
                // owns it. Bubble it up. (Mutation is checked against the union
                // of free-var writes folded in above.)
                if !is_own
                    && free_writes.contains(sym)
                    && (escapes || !sym.with_str(|s| s.starts_with('\\')))
                {
                    needs_cell_free.insert(*sym);
                }
            }
            // An escaping closure that looks names up reflectively reads this
            // frame's lexicals through its capture, ahead of its callers
            // (ADR-12529 phase 3, `env::static_link`), so a plain scalar it may
            // name must be a cell it shares with this frame: a snapshot would
            // miss every later write. Which names it reads is known only at
            // run time, so that is every one this frame declares.
            if escapes && nested.static_name_lookup {
                for name in &self.locals {
                    if crate::env::is_plain_user_lexical(name)
                        && !name.starts_with(['@', '%', '&', '$'])
                    {
                        let sym = Symbol::intern(name);
                        captured_mutated.insert(sym);
                        needs_cell.insert(sym);
                    }
                }
            }
            // Bubble cell requirements that originated deeper in the subtree.
            for sym in &nested.needs_cell_free_vars {
                if sym.with_str(|s| own.contains(s)) {
                    // We declare this local; it must be a shared cell here.
                    captured_mutated.insert(*sym);
                    needs_cell.insert(*sym);
                } else {
                    // Still a free var here; keep bubbling toward the owner.
                    needs_cell_free.insert(*sym);
                }
            }
            // A named sub this closure declares writes the variable: no op of
            // the closure itself shows the write, so the scan above never saw
            // it. Without a cell the closure captures a snapshot, and the sub
            // writes only that (`gather { my sub f { $i = 5 }; f() }`,
            // #23982). An `@`/`%` shares its container already.
            for sym in &nested.needs_cell_named_sub_free {
                if sym.with_str(|s| s.starts_with(['@', '%', '&', '\\'])) {
                    continue;
                }
                if !sym.with_str(|s| own.contains(s)) {
                    needs_cell_free.insert(*sym);
                    continue;
                }
                // Our same-named local declared after the closure is another
                // variable (see `declared_at_emit` above).
                let slot = nested
                    .free_var_syms
                    .iter()
                    .position(|free| free == sym)
                    .and_then(|i| nested.free_var_parent_slots.get(i));
                if !matches!(slot, Some(None)) {
                    captured_mutated.insert(*sym);
                    needs_cell.insert(*sym);
                    if let Some(Some(slot)) = slot {
                        needs_cell_slots.insert(*slot);
                    }
                }
            }
        }
        // Escaping-our-sub cell requirements bubbled up from nested scopes (an
        // `our sub` declared inside a nested block whose captured lexical we own).
        let mut nceos: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        let mut nceos_free: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        for nested in &self.closure_compiled_codes {
            for sym in &nested.needs_cell_escaping_our_sub_free {
                if sym.with_str(|s| own.contains(s)) {
                    nceos.insert(*sym);
                } else {
                    nceos_free.insert(*sym);
                }
            }
        }
        // Named-sub decl-site boxing (kept entirely separate from the closure
        // analysis above): a local that a directly-nested named sub WRITES must be
        // a shared cell so the sub's by-name env write and the owner's slot read
        // alias one cell, enabling cross-call accumulation. Only WRITES count (a
        // read-only capture works through the env snapshot); only own locals are
        // boxed here, non-own (ancestor) writes bubble up via
        // `needs_cell_named_sub_free`. This never touches `needs_cell`/closures, so
        // it cannot over-box an unrelated same-named local (e.g. a `let`-restored
        // var in a sibling block).
        let mut ncns: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        let mut ncns_free: std::collections::HashSet<Symbol> = std::collections::HashSet::new();
        for (nf_cell_requirements, nf_ncns_free) in &self.named_sub_captures {
            for sym in nf_cell_requirements {
                if sym.with_str(|s| own.contains(s)) {
                    ncns.insert(*sym);
                } else {
                    ncns_free.insert(*sym);
                }
            }
            for sym in nf_ncns_free {
                if sym.with_str(|s| own.contains(s)) {
                    ncns.insert(*sym);
                } else {
                    ncns_free.insert(*sym);
                }
            }
        }
        // A closure hands on what the named subs in it write of ours: they write
        // through the closure's capture, which may run after this frame moved on
        // or below a caller with a variable of the same name (#23982).
        for nested in &self.closure_compiled_codes {
            for sym in &nested.needs_cell_named_sub_free {
                if !sym.with_str(|s| own.contains(s)) {
                    ncns_free.insert(*sym);
                    continue;
                }
                // Our local of that name may be a later sibling's declaration.
                let declared_at_emit = nested
                    .free_var_syms
                    .iter()
                    .position(|free| free == sym)
                    .and_then(|i| nested.free_var_parent_slots.get(i))
                    .is_none_or(Option::is_some);
                if declared_at_emit {
                    ncns.insert(*sym);
                }
            }
        }
        self.needs_cell_named_sub = sorted_by_name(ncns);
        self.needs_cell_named_sub_free = sorted_by_name(ncns_free);
        // Escaping-our-sub decl-site boxing: a local that a directly-nested
        // `our sub` READS or WRITES must be boxed into a shared cell AND persisted
        // (the registry routine outlives the block, with no closure env), so a call
        // after the block reads the live cell. Both reads and writes count here —
        // unlike `needs_cell_named_sub` (writes only), because a read-only capture
        // would otherwise resolve to `Nil` once the block scope is gone.
        // EXCLUDE `our`-declared vars: an `our sub` that reads an `our $msg` in the
        // same package block resolves it through the package/our store (handled by
        // the existing `GetGlobal` fallbacks), NOT the escaping-my-lexical cell. The
        // captured name maps to a local slot that is also recorded in `our_locals`.
        let our_slots: std::collections::HashSet<usize> =
            self.our_locals.iter().map(|(slot, _)| *slot).collect();
        for syms in &self.escaping_our_sub_captures {
            for sym in syms {
                let is_our_local = sym.with_str(|s| {
                    self.locals
                        .iter()
                        .position(|l| l == s)
                        .is_some_and(|slot| our_slots.contains(&slot))
                });
                if is_our_local {
                    continue;
                }
                if sym.with_str(|s| own.contains(s)) {
                    nceos.insert(*sym);
                } else {
                    nceos_free.insert(*sym);
                }
            }
        }
        self.needs_cell_escaping_our_sub = sorted_by_name(nceos);
        self.needs_cell_escaping_our_sub_free = sorted_by_name(nceos_free);
        // A `my enum`'s type and variant names are this code's OWN lexical
        // bindings, but they get no local slot, so every bareword read of one
        // landed in `free` above. Left there, the free-var exemption in the
        // closure-exit writeback filters would push the block-private binding
        // back onto a same-named caller lexical. See `my_declared_enum_sym`.
        if !self.my_declared_enum_sym.is_empty() {
            free.retain(|sym| !self.my_declared_enum_sym.contains(sym));
        }
        // A plain-scalar for-loop parameter (`for @a -> $i {...}`) is this
        // code's OWN binding, never something to capture from an enclosing
        // scope. See `for_loop_param_syms`.
        // A name the chunk also reads outside the loop while no loop binds
        // it is a forced capture of the enclosing frame's lexical (#13420):
        // it stays free.
        if !self.for_loop_param_syms.is_empty() {
            free.retain(|sym| {
                !self.for_loop_param_syms.contains(sym) || self.forced_free_var_syms.contains(sym)
            });
        }
        // ADR-0032 D1 populates `container_ref_capture_syms` at EMISSION time
        // inside `Compiler::emit_wrap_var_ref`, purely from "does `local_map`
        // (slot-addressed) own this name" -- which is also `false` for a
        // for-loop parameter or a `my enum`'s bareword bindings, since BOTH
        // are this code's own binding but deliberately never get a local
        // slot (see the two `free`-filtering blocks just above, whose
        // rationale applies identically here). Left unfiltered, a plain
        // `isa-ok($pair, Pair)` read of a for-loop's OWN `-> $pair {...}`
        // parameter was misclassified as an outer capture and bubbled a
        // bogus decl-site boxing request up to a same-named ANCESTOR `my`
        // that has nothing to do with the loop (`roast/S02-types/pair.t`:
        // `sub test2(%h) { for %h.pairs -> $pair { isa-ok($pair,Pair); ... } }`
        // corrupted a later, unrelated file-scope `my $pair`). Apply the same
        // two exclusions post-compile, mirroring `free_var_syms` exactly.
        if !self.container_ref_capture_syms.is_empty() {
            if !self.my_declared_enum_sym.is_empty() {
                self.container_ref_capture_syms
                    .retain(|sym| !self.my_declared_enum_sym.contains(sym));
            }
            if !self.for_loop_param_syms.is_empty() {
                self.container_ref_capture_syms
                    .retain(|sym| !self.for_loop_param_syms.contains(sym));
            }
        }
        let mut nested_written: Vec<Symbol> = Vec::new();
        for sym in self.nested_routine_free_writes.iter().flatten().chain(
            self.closure_compiled_codes
                .iter()
                .flat_map(|n| n.nested_sub_written_free.iter()),
        ) {
            if !sym.with_str(|s| own.contains(s)) && !nested_written.contains(sym) {
                nested_written.push(*sym);
            }
        }
        self.nested_sub_written_free = nested_written;
        self.free_var_syms = sorted_by_name(free);
        self.outer_ref_names = outer_ref_names;
        self.free_var_writes = sorted_by_name(free_writes);
        self.free_var_rebinds = sorted_by_name(free_rebinds);
        for sym in own_rebinds {
            let slots: Vec<u32> = sym.with_str(|s| {
                self.locals
                    .iter()
                    .enumerate()
                    .filter(|(_, l)| l.as_str() == s)
                    .map(|(i, _)| i as u32)
                    .collect()
            });
            for slot in slots {
                self.note_rebound_slot(Some(slot));
            }
        }
        self.free_var_container_writes = sorted_by_name(free_container_writes);
        self.free_var_call_arg_syms = sorted_by_name(free_call_arg_syms);
        self.captured_mutated_locals = sorted_by_name(captured_mutated);
        self.needs_cell_locals = sorted_by_name(needs_cell);
        // ADR-21433 D1: a slot a `.VAR` here reflects is boxed at its
        // declaration, so its `.VAR` identity is the cell's from the first
        // statement on, and each activation of the declaration (a loop
        // iteration, a call) is a fresh cell with an identity of its own
        // (#22127): a name-keyed reflection cache cannot tell activations
        // apart on a cell-less slot. Slot-addressed: a same-named local of a
        // sibling block is a different declaration.
        for slot in std::mem::take(&mut self.var_reflected_slots) {
            if !self.needs_cell_ref_capture_slots.contains(&slot) {
                self.needs_cell_ref_capture_slots.push(slot);
            }
        }
        self.needs_cell_regex = sorted_by_name(needs_cell_regex);
        // A self-capturing declaration only matters when the local actually gets a
        // cell — otherwise there is no cell for the declaration to preserve.
        self.self_capture_decl_locals = sorted_by_name(
            self_capture_decl
                .into_iter()
                .filter(|sym| self.needs_cell_locals.contains(sym)),
        );
        for (cc_idx, sym) in self_capture_closures {
            if self.self_capture_decl_locals.contains(&sym)
                && let Some(nested) = self.closure_compiled_codes.get_mut(cc_idx as usize)
            {
                let nested = Arc::make_mut(nested);
                if !nested.captures_own_declaration.contains(&sym) {
                    nested.captures_own_declaration.push(sym);
                }
            }
        }
        self.needs_cell_free_vars = sorted_by_name(needs_cell_free);
        // Tell each closure we embed which of ITS free variables we (the creating
        // frame) vouch for: a plain lexical we declare and never mutate after the
        // capture op runs. Only such a capture can be installed with overwrite
        // semantics at call time — see `authoritative_free_vars`. This is the one
        // place that knows `captured_mutated`, and the nested codes are still
        // uniquely owned here, so `make_mut` does not clone.
        // A type capture (`::T` in the signature, the local `__type_capture__T`)
        // binds `T` once and is never reassigned, so a closure that names `T`
        // keeps ITS creator's type however the caller has bound `T`.
        let type_capture_syms: Vec<Symbol> = self
            .locals
            .iter()
            .filter_map(|name| name.strip_prefix(crate::ast::TYPE_CAPTURE_PREFIX))
            .filter(|bare| !bare.is_empty())
            .map(Symbol::intern)
            .collect();
        let mut vouched: std::collections::HashSet<Symbol> = self
            .locals
            .iter()
            .filter(|name| crate::env::is_user_lexical_or_term_key(name))
            .map(|name| Symbol::intern(name))
            .filter(|sym| {
                // Reassigned / inc-dec'd by name (directly or by a nested closure).
                !self.captured_mutated_locals.contains(sym)
                    // Mutated in place as a container — invisible to `self_mutated`,
                    // but a `%h<k> = v` that copy-on-writes still strands the capture.
                    && !own_container_writes.contains(sym)
                    // Handed to a call, where an `is rw` param can write it back —
                    // making a by-value overwrite-install go stale (`my $x = ...;
                    // my $c = -> { $x }; mutate($x); $c()` must see the writeback).
                    // EXCEPTION: a `:=`-bound scalar is an immutable binding — it is
                    // never reassigned and (when bound to a value/attribute result,
                    // the zef `my $path := $candi.uri` shape) has no source container
                    // an rw param could write through, so its captured snapshot can
                    // never go stale. Vouching for it lets a closure that carries it
                    // into a foreign frame with a same-named parameter still resolve
                    // its own lexical binding (the misresolution otherwise picks up
                    // the callee's `$path`). See `scalar_bind_locals`.
                    && (!own_call_arg_sources.contains(sym)
                        || self.scalar_bind_locals.contains(sym))
            })
            .collect();
        // A `hyper for` / `race for` runs its inline body bytecode on worker
        // threads, not a closure, so the closure scan above never sees the
        // body's references as captures. Every own lexical the body names is
        // an escaping capture all the same (ADR-16595 rule 2): it gets the
        // declaration-site cell, so a worker reaches it through the cell
        // instead of a name-keyed lane.
        for (pos, op) in self.ops.iter().enumerate() {
            let OpCode::ForLoop(spec) = op else { continue };
            if !spec.threaded {
                continue;
            }
            for slot in self.threaded_body_shared_slots(pos + 1, spec.body_end as usize) {
                escaping_captured_own.insert(Symbol::intern(&self.locals[slot]));
            }
        }
        vouched.extend(type_capture_syms);
        // ADR-0055 §7.3 / ADR-0025 slice 2: the dichotomy "an escaping-captured
        // plain scalar is either authoritative or a shared cell" is only
        // exhaustive if the complement of the vouch also gets a cell. Compute it
        // here, where `vouched` is known.
        //
        // A frame's own PARAMETERS are INCLUDED. Excluding them here (the
        // original shape of this filter) cost exactly the case the dichotomy
        // exists to close — a capture of a parameter that was itself handed to a
        // call had NEITHER defence, so a same-named lexical in whatever frame
        // happened to be calling won. The Cro::HTTP state leak that motivated the
        // exclusion is real, but it is not caused by the cell: it is caused by
        // `box_captured_lexicals` publishing the cell into the name-keyed
        // `shared_vars` lane, and that is where parameters are excluded now.
        self.needs_cell_unvouched_locals = sorted_by_name(
            escaping_captured_own
                .iter()
                .copied()
                .filter(|sym| !vouched.contains(sym))
                .filter(|sym| {
                    sym.with_str(|s| {
                        // `box_captured_lexicals` boxes `$` scalars and, for this
                        // unvouched-escaping case only, `&` code lexicals; an
                        // `@`/`%` lexical takes the decl-site container cell
                        // instead (`needs_cell_captured_containers`, just below).
                        //
                        // `&` used to be excluded here alongside `@`/`%`, but it has
                        // no decl-site cell to fall back on, so it landed in NEITHER
                        // complement: a reassigned `&f` captured by an escaping
                        // closure had neither the vouch nor a cell, and a same-named
                        // `&` lexical in the calling frame won. That is exactly the
                        // hole the dichotomy exists to close.
                        crate::env::is_plain_user_lexical(s) && !s.starts_with(['@', '%'])
                    })
                }),
        );
        // The container half. Unlike the scalar half above it is NOT limited to
        // the vouch's complement: a vouched container still needs the cell to be
        // reachable from another thread without the name-keyed lane (ADR-16595
        // rule 1; see the field's doc comment). It is delivered at the
        // DECLARATION site rather than at each capture, so the set is computed
        // here but consumed by `exec_set_local_op`.
        //
        // An `is <Type>` variable trait used to exclude its name here as well.
        // `my %h is BagHash = a => 1, b => 0, c => 2` builds a plain Hash at the
        // declaration store and lets `ApplyVarTrait` coerce it to the QuantHash
        // afterwards, reading the slot back to find the initial values; a cell
        // in that slot was not the Hash it looked for, so the initialiser was
        // dropped and `%h` came out with one key instead of two
        // (`roast/S02-types/baghash.t`, `mixhash.t`). Same-named `my` locals
        // share one slot, so that exclusion was by NAME across the whole frame
        // — one `my %h is BagHash` anywhere in a frame opted EVERY `%h` in it
        // out of the cell, and a mutating capture of an unrelated `%h` then lost
        // to a same-named caller local. `exec_apply_var_trait_op` reads and
        // writes through the cell now (`read_var_trait_target` /
        // `write_var_trait_target`), so the name scan is gone.
        //
        // An own `@`/`%` a nested closure REBINDS (`{ @y := [3] }`) takes the
        // decl-site cell too, escaping or not: the capture then wraps it in a
        // binding cell (`box_captured_lexicals`), which the closure's rebind
        // reseats and this frame's slot shares. Without it the rebind landed
        // in the closure's env alone, and only the call's return merge carried
        // it back (ADR-12529 §3, slice 25).
        let mut decl_cell_containers: std::collections::HashSet<Symbol> =
            escaping_captured_own.into_iter().collect();
        decl_cell_containers.extend(nested_rebound_own);
        self.needs_cell_captured_containers =
            sorted_by_name(decl_cell_containers.into_iter().filter(|sym| {
                sym.with_str(|s| crate::env::is_plain_user_lexical(s) && s.starts_with(['@', '%']))
            }));
        for nested in &mut self.closure_compiled_codes {
            let authoritative: Vec<Symbol> = nested
                .free_var_syms
                .iter()
                .filter(|sym| vouched.contains(sym))
                .copied()
                .collect();
            if authoritative.is_empty() && nested.authoritative_free_vars.is_empty() {
                continue;
            }
            let nested_mut = Arc::make_mut(nested);
            nested_mut.authoritative_free_vars = authoritative;
            // Transitive vouching: a vouched capture stays authoritative
            // arbitrarily deep in this closure's subtree, as long as no
            // intermediate closure redeclares the name. The vouch already
            // guarantees the ENTIRE subtree never writes the name (nested
            // free-var writes fold into `captured_mutated` here, at the
            // declaring frame), so a grandchild's snapshot — taken from its own
            // creator's frame, where this same vouched value was installed —
            // cannot go stale either. Without this, a closure created inside
            // another closure's frame lost its authority the moment it escaped:
            // the middle frame cannot vouch (the name is not ITS local), so a
            // same-named lexical in the eventual calling frame shadowed the
            // capture again — the exact #4510 bug, one level deeper.
            let names = nested_mut.authoritative_free_vars.clone();
            for child in nested_mut.closure_compiled_codes.iter_mut() {
                Self::propagate_authoritative_down(child, &names);
            }
        }
    }

    /// Hand the names a frame vouches for to every closure nested in this
    /// recompiled body, as `compute_free_vars` does at the declaring frame (a
    /// `gather` body is compiled afresh at run time, so the pass that already
    /// ran on its analysis closure never reached the copy that executes).
    // Cost: O(c * n), c = closures nested in the body, n = `names`.
    pub fn inherit_authoritative_free_vars(&mut self, names: &[Symbol]) {
        if names.is_empty() {
            return;
        }
        for child in &mut self.closure_compiled_codes {
            Self::propagate_authoritative_down(child, names);
        }
    }

    /// Append `names` to the authoritative set of `cc` (when it captures them)
    /// and recurse into its closure subtree, stopping at any level that
    /// redeclares a name — from there down the name is a different binding.
    /// See the transitive-vouching comment in `compute_free_vars`.
    fn propagate_authoritative_down(cc: &mut std::sync::Arc<CompiledCode>, names: &[Symbol]) {
        let live: Vec<Symbol> = names
            .iter()
            .filter(|sym| sym.with_str(|s| !cc.locals.iter().any(|l| l == s)))
            .copied()
            .collect();
        if live.is_empty() {
            return;
        }
        let cc_mut = Arc::make_mut(cc);
        for sym in &live {
            if cc_mut.free_var_syms.contains(sym) && !cc_mut.authoritative_free_vars.contains(sym) {
                cc_mut.authoritative_free_vars.push(*sym);
            }
        }
        for child in cc_mut.closure_compiled_codes.iter_mut() {
            Self::propagate_authoritative_down(child, &live);
        }
    }

    /// The constant-pool index of a *pure scalar read* of a lexical by name — the
    /// only op `compute_upvalues` rewrites to `GetUpvalue` (Phase 1). Deliberately
    /// a strict subset of [`Self::op_name_const_idx`]: it excludes every
    /// read-write / write op (`PostIncrement`, `AssignExpr`, …) and the array/hash
    /// reads (`GetArrayVar`/`GetHashVar`), so only a scalar free variable the
    /// closure never mutates is ever a candidate.
    fn op_upvalue_read_const_idx(op: &OpCode) -> Option<u32> {
        match op {
            OpCode::GetGlobal(idx, _)
            | OpCode::GetGlobalDeferred(idx, _)
            | OpCode::GetArrayVar(idx)
            | OpCode::GetHashVar(idx) => Some(*idx),
            _ => None,
        }
    }

    /// Promote this closure's *read-only plain-lexical* free variables to
    /// index-based upvalues: rewrite their pure-read ops to `GetUpvalue(i)` and
    /// record the captured order in `upvalue_syms`. Must run AFTER
    /// `compute_free_vars` / `compute_needs_env_sync` (it consumes `free_var_syms`,
    /// `free_var_writes`, `free_var_container_writes`).
    ///
    /// Conservative by design (Phase 1):
    /// - A variable is eligible only if it is a plain user lexical, is NEVER
    ///   written anywhere in the closure subtree (not in `free_var_writes` /
    ///   `free_var_container_writes`), and appears in this code's ops only through
    ///   pure-read ops. Read-only capture means the by-value-or-cell snapshot in
    ///   the upvalue array observes the creator's container correctly (a mutated
    ///   capture is boxed into a shared `ContainerRef` cell, which the snapshot
    ///   clones), so reads stay coherent without any write-back.
    pub fn compute_upvalues(&mut self, runtime_bound: &std::collections::HashSet<Symbol>) {
        self.inherit_child_lexsub_refs();
        let own: std::collections::HashSet<&str> = self.locals.iter().map(|s| s.as_str()).collect();
        let written: std::collections::HashSet<Symbol> = self
            .free_var_writes
            .iter()
            .chain(self.free_var_container_writes.iter())
            .copied()
            .collect();
        // Eligible = free, read-only, plain *scalar* user lexical, not an own
        // local. Scalars are stored sigil-less ("$x" -> "x"); arrays/hashes/subs
        // ("@a"/"%h"/"&f") are excluded in Phase 1 (their reads use distinct ops
        // and shared-container semantics handled separately). `runtime_bound`
        // excludes names this body binds at call time but that read via GetGlobal
        // (sub-signature capture params like `|c(Str $x)`), which only LOOK free.
        // A free `&name` is eligible on the same terms, but only its CALLS
        // are rewritten (`CallOnCodeVar::upvalue`): a value read (`&p` as an
        // argument) keeps resolving by name.
        // A block-declared routine this body reads (`lexsub_refs`) is a free
        // `&name` on the same terms, whether or not the free-variable pass saw
        // the read: only a nested closure may name it.
        let lexsub_syms: Vec<Symbol> = self
            .lexsub_refs
            .iter()
            .map(|n| n.with_str(|n| Symbol::intern(&format!("&{n}"))))
            .collect();
        let eligible_code: std::collections::HashSet<Symbol> = self
            .free_var_syms
            .iter()
            .chain(lexsub_syms.iter())
            .copied()
            .filter(|sym| !written.contains(sym))
            .filter(|sym| !runtime_bound.contains(sym))
            .filter(|sym| !self.captures_raw_container(*sym))
            .filter(|sym| {
                sym.with_str(|s| {
                    s.starts_with('&') && crate::env::is_plain_user_lexical(s) && !own.contains(s)
                })
            })
            .collect();
        let eligible: std::collections::HashSet<Symbol> = self
            .free_var_syms
            .iter()
            .copied()
            .filter(|sym| !written.contains(sym))
            .filter(|sym| !runtime_bound.contains(sym))
            // ADR-0032 D3b: a name whose raw container is captured by
            // `WrapVarRef` anywhere in this code (`container_ref_capture_syms`,
            // populated by D1 during THIS code's own compile, which precedes
            // this post-compile pass) must keep reading through `GetGlobal`
            // so `exec_wrap_var_ref_op`'s by-name env-cell recovery (D3a)
            // still applies. `GetUpvalue` reads `val.into_deref()` — an
            // unconditional strip that would defeat D1/D2 for the exact
            // shape they exist to fix.
            .filter(|sym| !self.captures_raw_container(*sym))
            // A name a by-name loop parameter also binds in this chunk keeps
            // its by-name reads: inside the loop they must see the parameter's
            // env binding, which an upvalue read would bypass (#13420).
            .filter(|sym| !self.for_loop_param_syms.contains(sym))
            .filter(|sym| {
                sym.with_str(|s| {
                    // A lifted `BEGIN <expr>`'s value slot is a unit-level
                    // scalar the prologue assigns once, before anything that
                    // could capture it runs: a plain read-only outer lexical,
                    // though its internal name is not a user's.
                    (crate::env::is_user_lexical_or_term_key(s)
                        || crate::anon_names::is_begin_value_slot(s)
                        // The binding of an enclosing scope's `my class A`.
                        || crate::term_names::is_lexical_type_key(s))
                        && !s.starts_with('&')
                        && !own.contains(s)
                        // `%$h` / `@$a` read through `GetHashVar("%h")`, which
                        // falls back to this code's own bare `h`: not free.
                        && !s
                            .strip_prefix(['@', '%'])
                            .is_some_and(|bare| own.contains(bare))
                })
            })
            .collect();
        // A container whose own name this code loads as a string constant is
        // addressed by name at run time: an atomic helper (`cas(@a[0], ...)`
        // compiles to `__mutsu_cas_array_elem("@a", @a, ...)`) writes the env
        // binding, which an upvalue snapshot would not see.
        let mut eligible = eligible;
        if !eligible.is_empty() {
            for op in &self.ops {
                if let OpCode::LoadConst(idx) = op
                    && let Some(ValueView::Str(name)) =
                        self.constants.get(*idx as usize).map(Value::view)
                    && name.starts_with(['@', '%'])
                {
                    eligible.remove(&Symbol::intern(&name));
                }
            }
        }
        // A free plain scalar this chunk assigns with `=` (ADR-18244 stage B):
        // its creator boxed it into a shared cell, which the upvalue array
        // freezes, so the store writes through that cell
        // (`OpCode::SetUpvalue`) and the reads read it, instead of resolving
        // the name. A name with any other binding traffic keeps its by-name
        // ops: rebound (`:=`), container-written, a by-name loop parameter's
        // or a captured raw container's, or loaded as a string (an atomic
        // helper addresses it by name).
        let store_eligible: std::collections::HashSet<Symbol> = if self.free_var_writes.is_empty() {
            std::collections::HashSet::new()
        } else {
            let mut set: std::collections::HashSet<Symbol> = self
                .free_var_writes
                .iter()
                .copied()
                .filter(|sym| !runtime_bound.contains(sym))
                .filter(|sym| !self.free_var_rebinds.contains(sym))
                .filter(|sym| !self.free_var_container_writes.contains(sym))
                .filter(|sym| !self.captures_raw_container(*sym))
                .filter(|sym| !self.for_loop_param_syms.contains(sym))
                .filter(|sym| {
                    sym.with_str(|s| {
                        !s.starts_with(['@', '%', '&', '$', '\\'])
                            && crate::env::is_plain_user_lexical(s)
                            && !own.contains(s)
                    })
                })
                .collect();
            if !set.is_empty() {
                for op in &self.ops {
                    if let OpCode::LoadConst(idx) = op
                        && let Some(ValueView::Str(name)) =
                            self.constants.get(*idx as usize).map(Value::view)
                    {
                        let bare = name.strip_prefix('$').unwrap_or(&name);
                        set.retain(|sym| sym.with_str(|s| s != bare));
                    }
                }
            }
            set
        };
        if eligible.is_empty() && eligible_code.is_empty() && store_eligible.is_empty() {
            return;
        }
        // Assign indices in first-read order so the rewrite and the captured
        // `upvalue_syms` array stay aligned and deterministic. Record the exact op
        // positions to rewrite in the same pass (avoids a second self.ops borrow).
        let mut index_of: std::collections::HashMap<Symbol, u32> = std::collections::HashMap::new();
        let mut syms: Vec<Symbol> = Vec::new();
        let mut rewrites: Vec<(usize, u32, u32)> = Vec::new();
        let mut store_rewrites: Vec<(usize, u32, u32)> = Vec::new();
        let mut code_rewrites: Vec<(usize, u32)> = Vec::new();
        let mut code_var_reads: Vec<(u32, u32)> = Vec::new();
        for (op_pos, op) in self.ops.iter().enumerate() {
            if !store_eligible.is_empty()
                && let OpCode::SetGlobal(idx, _) = op
                && let Some(ValueView::Str(name)) =
                    self.constants.get(*idx as usize).map(Value::view)
            {
                let sym = Symbol::intern(&name);
                if store_eligible.contains(&sym) {
                    let uv = *index_of.entry(sym).or_insert_with(|| {
                        let n = syms.len() as u32;
                        syms.push(sym);
                        n
                    });
                    store_rewrites.push((op_pos, uv, *idx));
                }
            }
            if let Some(idx) = Self::op_upvalue_read_const_idx(op)
                && let Some(ValueView::Str(name)) =
                    self.constants.get(idx as usize).map(Value::view)
            {
                let sym = Symbol::intern(&name);
                if eligible.contains(&sym)
                    || (store_eligible.contains(&sym)
                        && matches!(op, OpCode::GetGlobal(..) | OpCode::GetGlobalDeferred(..)))
                {
                    let uv = *index_of.entry(sym).or_insert_with(|| {
                        let n = syms.len() as u32;
                        syms.push(sym);
                        n
                    });
                    rewrites.push((op_pos, uv, idx));
                }
            }
            if !lexsub_syms.is_empty()
                && let OpCode::GetCodeVar(name_idx) = op
                && let Some(name) = self
                    .constants
                    .get(*name_idx as usize)
                    .and_then(Value::as_str)
                && self.lexsub_refs.iter().any(|r| r.with_str(|r| r == name))
            {
                let sym = Symbol::intern(&format!("&{name}"));
                if eligible_code.contains(&sym) {
                    let uv = *index_of.entry(sym).or_insert_with(|| {
                        let n = syms.len() as u32;
                        syms.push(sym);
                        n
                    });
                    code_var_reads.push((*name_idx, uv));
                }
            }
            if !eligible_code.is_empty()
                && let OpCode::CallOnCodeVar { name_idx, .. } = op
                && let Some(ValueView::Str(name)) =
                    self.constants.get(*name_idx as usize).map(Value::view)
            {
                let sym = Symbol::intern(&format!("&{}", name.as_str()));
                if eligible_code.contains(&sym) {
                    let uv = *index_of.entry(sym).or_insert_with(|| {
                        let n = syms.len() as u32;
                        syms.push(sym);
                        n
                    });
                    code_rewrites.push((op_pos, uv));
                }
            }
        }
        // A free `&name` this chunk only hands on -- a nested closure calls
        // it through its own upvalue -- still gets an index here, so the
        // nested closure's capture can take the binding from this frame's
        // upvalue array instead of resolving the name (`capture_upvalues`).
        // `eligible_code` is a hash set: walk it in name order so the indices
        // (stored in the precomp cache) do not depend on per-process hashing.
        // A regex literal's free name (`/ $bm /` in a method reading the
        // class body's `our $bm`) is resolved when the literal is evaluated,
        // with no `GetGlobal` of its own to rewrite: give it an index too, so
        // `capture_regex_closure` reads the same binding a `GetUpvalue` would.
        for op in &self.ops {
            if let OpCode::LoadRegexClosure { captures, .. } = op {
                for (sym, slot) in captures.iter() {
                    if *slot == crate::opcode::NOT_A_LOCAL
                        && eligible.contains(sym)
                        && !index_of.contains_key(sym)
                    {
                        index_of.insert(*sym, syms.len() as u32);
                        syms.push(*sym);
                    }
                }
            }
        }
        // So does a lexical type of an enclosing scope.
        let mut handed_on: Vec<Symbol> = eligible_code
            .iter()
            .chain(
                eligible
                    .iter()
                    .filter(|sym| sym.with_str(crate::term_names::is_lexical_type_key)),
            )
            .copied()
            .collect();
        handed_on.sort_by_cached_key(|sym| sym.with_str(str::to_owned));
        for sym in &handed_on {
            if !index_of.contains_key(sym)
                && self
                    .closure_compiled_codes
                    .iter()
                    .any(|child| child.upvalue_syms.contains(sym))
            {
                index_of.insert(*sym, syms.len() as u32);
                syms.push(*sym);
            }
        }
        if syms.is_empty() {
            return;
        }
        let any_rewrite = !rewrites.is_empty();
        for (op_pos, uv, name_idx) in rewrites {
            self.ops[op_pos] = if matches!(self.ops[op_pos], OpCode::GetGlobalDeferred(..)) {
                OpCode::GetUpvalueDeferred {
                    index: uv,
                    name_idx,
                }
            } else {
                OpCode::GetUpvalue {
                    index: uv,
                    name_idx,
                }
            };
        }
        for (op_pos, uv, name_idx) in store_rewrites {
            self.ops[op_pos] = OpCode::SetUpvalue {
                index: uv,
                name_idx,
            };
        }
        if any_rewrite {
            self.fuse_upvalue_index_reads();
        }
        self.bind_code_var_calls(&code_rewrites);
        code_var_reads.sort_unstable();
        code_var_reads.dedup();
        self.code_var_upvalue_reads = code_var_reads;
        self.upvalue_syms = syms;
    }

    /// Give each `CallOnCodeVar` at `calls`' positions its upvalue index, and
    /// the same index to the ops that ask that callee's signature about an
    /// argument.
    // Cost: O(n) when `calls` is not empty, plus O(m * c), n = ops, m = marks
    // of a code variable, c = calls.
    pub fn bind_code_var_calls(&mut self, calls: &[(usize, u32)]) {
        if calls.is_empty() {
            return;
        }
        let mut names = Vec::with_capacity(calls.len());
        for &(op_pos, uv) in calls {
            if let OpCode::CallOnCodeVar {
                upvalue, name_idx, ..
            } = &mut self.ops[op_pos]
            {
                *upvalue = Some(uv);
                names.push((*name_idx, uv));
            }
        }
        for op in &mut self.ops {
            if let Some(RwArgCallee::CodeVar {
                name_idx, upvalue, ..
            }) = op.rw_arg_callee_mut()
                && let Some((_, uv)) = names.iter().find(|(name, _)| name == name_idx)
            {
                *upvalue = Some(*uv);
            }
        }
    }

    /// Whether an op of this code reads the raw container of the captured
    /// variable `sym` by name, which an upvalue read would strip.
    // Cost: O(c), c = captured raw containers.
    pub(crate) fn captures_raw_container(&self, sym: Symbol) -> bool {
        self.container_ref_capture_syms.contains(&sym) && !self.deferred_root_syms.contains(&sym)
    }

    /// Carry the block-declared routines the nested closures read
    /// (`lexsub_refs`) into this body's own list, unless this body declares
    /// the routine itself: it then creates those closures with its own
    /// activation's binding, while an enclosing closure hands the binding on
    /// through its upvalue array.
    // Cost: O(o + c * r * p), o = this body's ops, c = nested closures and
    // regex literals, r = their refs, p = this body's routine declarations.
    fn inherit_child_lexsub_refs(&mut self) {
        let mut inherited: Vec<Symbol> = Vec::new();
        for child in &self.closure_compiled_codes {
            for name in &child.lexsub_refs {
                if !self.lexsub_refs.contains(name)
                    && !inherited.contains(name)
                    && !self.sub_decl_plans.iter().any(|p| p.name == *name)
                {
                    inherited.push(*name);
                }
            }
        }
        // A regex literal holds the bindings its code calls: a routine of a
        // scope around this body is handed on to it like to a closure.
        for op in &self.ops {
            let OpCode::LoadRegexClosure { captures, .. } = op else {
                continue;
            };
            for (amp, slot) in captures.iter() {
                if *slot != LEXSUB_BINDING {
                    continue;
                }
                let name = amp.with_str(|n| Symbol::intern(n.trim_start_matches('&')));
                if !self.lexsub_refs.contains(&name)
                    && !inherited.contains(&name)
                    && !self.sub_decl_plans.iter().any(|p| p.name == name)
                {
                    inherited.push(name);
                }
            }
        }
        self.lexsub_refs.extend(inherited);
    }

    /// Store a compiled closure body and return its index. `escapes` records
    /// whether the closure was created in an escaping position (see
    /// `closure_escapes`); the two Vecs are kept index-aligned in lockstep.
    pub fn add_closure_code(&mut self, code: CompiledCode, escapes: bool) -> u32 {
        // A closure nested in a method body resolves `%_` through the method's
        // env, so its mention counts as this code's.
        self.may_observe_named_slurpy |= code.may_observe_named_slurpy;
        self.reads_routine_magical |= code.reads_routine_magical;
        let idx = self.closure_compiled_codes.len() as u32;
        self.closure_compiled_codes.push(Arc::new(code));
        self.closure_escapes.push(escapes);
        idx
    }

    /// Bake one emit point's lexical scope chain, returning the index a
    /// `SymbolicDeref` carries. Not deduped: symbolic deref is rare, and two
    /// sites almost never share a chain anyway.
    pub fn add_lex_scope_chain(&mut self, chain: crate::lex_scope::LexScopeChain) -> u32 {
        let idx = self.lex_scopes.len() as u32;
        self.lex_scopes.push(Arc::new(chain));
        idx
    }

    pub fn emit(&mut self, op: OpCode) -> usize {
        if matches!(op, OpCode::OnceExpr { .. } | OpCode::FirstPhaser { .. }) {
            self.has_once = true;
        }
        if !self.uses_samewith
            && let OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } = &op
            && let Some(v) = self.constants.get(*name_idx as usize)
            && let ValueView::Str(s) = v.view()
            && s.as_str() == "samewith"
        {
            self.uses_samewith = true;
        }
        if !self.reads_routine_magical
            && let OpCode::GetCodeVar(name_idx)
            | OpCode::GetCodeVarLocal { name_idx, .. }
            | OpCode::CallOnCodeVar { name_idx, .. } = &op
            && let Some(v) = self.constants.get(*name_idx as usize)
            && let ValueView::Str(s) = v.view()
            && s.as_str() == "?ROUTINE"
        {
            self.reads_routine_magical = true;
        }
        if !self.uses_callframe {
            match &op {
                // A direct `callframe(…)`/`callframes()` call observes the
                // caller frame; so do the CALLER:: pseudo-package variable ops.
                OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => {
                    if let Some(v) = self.constants.get(*name_idx as usize)
                        && let ValueView::Str(s) = v.view()
                        && matches!(
                            s.as_str(),
                            "callframe" | "callframes" | "__mutsu_caller_entry"
                        )
                    {
                        self.uses_callframe = true;
                    }
                }
                // `&?BLOCK` / `&?ROUTINE` read the frame's own code object off
                // the block stack, which only the frame-pushing paths keep.
                OpCode::GetCodeVar(name_idx) | OpCode::GetCodeVarLocal { name_idx, .. } => {
                    if let Some(v) = self.constants.get(*name_idx as usize)
                        && let ValueView::Str(s) = v.view()
                        && matches!(s.as_str(), "?BLOCK" | "?ROUTINE")
                    {
                        self.uses_callframe = true;
                    }
                }
                OpCode::GetCallerVar { .. }
                | OpCode::GetCallersVar { .. }
                | OpCode::CallerVarCell { .. }
                | OpCode::SetCallerVar { .. }
                | OpCode::GetCallerOuterVar { .. } => {
                    self.uses_callframe = true;
                }
                OpCode::GetPseudoStash(name_idx)
                | OpCode::GetPseudoStashKeyed(name_idx)
                | OpCode::IndexAssignPseudoStashNamed {
                    stash_name_idx: name_idx,
                    ..
                } => {
                    if let Some(value) = self.constants.get(*name_idx as usize)
                        && let ValueView::Str(name) = value.view()
                        && crate::qualified::segments(crate::symbol::Symbol::intern(
                            name.trim_end_matches("::"),
                        ))
                        .first()
                        .is_some_and(|part| *part == crate::sym!("CALLER"))
                    {
                        self.uses_callframe = true;
                    }
                }
                _ => {}
            }
        }
        if !self.may_observe_named_slurpy {
            // The escape hatches that reach a lexical without naming it in this
            // code's constant pool: `EVAL`ed source, symbolic deref
            // (`::('%_')`), the `CALLER::` pseudo-package ops, and an inner
            // routine/subset declaration whose body lives in `decl_plans`
            // rather than in the constants scanned by `add_constant`.
            self.may_observe_named_slurpy = match &op {
                OpCode::CallFunc { name_idx, .. }
                | OpCode::CallFuncNamed { name_idx, .. }
                | OpCode::GetBareWord(name_idx, _) => self
                    .constants
                    .get(*name_idx as usize)
                    .is_some_and(|v| match v.view() {
                        ValueView::Str(s) => matches!(s.as_str(), "EVAL" | "EVALFILE"),
                        _ => false,
                    }),
                OpCode::SymbolicDeref { .. }
                | OpCode::GetCallerVar { .. }
                | OpCode::SetCallerVar { .. }
                | OpCode::GetCallerOuterVar { .. }
                | OpCode::RegisterDecl(..)
                | OpCode::RegisterSubset { .. } => true,
                _ => false,
            };
        }
        if !self.uses_dispatcher
            && let OpCode::CallFunc { name_idx, .. }
            | OpCode::CallFuncNamed { name_idx, .. }
            // `callsame`/`nextsame`/`callwith`/`nextwith` written with no
            // parens/args (the common case) compile as a bareword term read
            // (`GetBareWord`), not a call opcode — `exec_get_bare_word_op`
            // dispatches those four names specially at runtime.
            | OpCode::GetBareWord(name_idx, _) = &op
            && let Some(v) = self.constants.get(*name_idx as usize)
            && let ValueView::Str(s) = v.view()
            && matches!(
                s.as_str(),
                "callsame" | "nextsame" | "callwith" | "nextwith"
            )
        {
            self.uses_dispatcher = true;
            CompileLatch::Dispatcher.set();
        }
        if !self.has_calls {
            // Every call opcode -- any of these can invoke a callee that writes
            // back an arbitrary captured variable into this frame's env. Keep
            // this list exhaustive: the closure writeback-skip's soundness
            // depends on it (a missed variant silently drops outward mutations).
            self.has_calls = matches!(
                op,
                OpCode::CallDefined
                    | OpCode::CallFunc { .. }
                    | OpCode::CallFuncNamed { .. }
                    | OpCode::CallMethod { .. }
                    | OpCode::CallMethodMut { .. }
                    | OpCode::CallMethodDynamic { .. }
                    | OpCode::CallMethodDynamicMut { .. }
                    | OpCode::CallOnValue { .. }
                    | OpCode::CallOnCodeVar { .. }
                    | OpCode::HyperMethodCall { .. }
                    | OpCode::HyperMethodCallDynamic { .. }
                    // The I/O ops internally dispatch a user `$*OUT`/`$*ERR`
                    // override's `print` (plus `.Str`/`.gist` coercion of the
                    // arguments), which can write captured-outer/`our`/dynamic
                    // variables into this frame's env — omitting them made
                    // `can_skip_merge` restore a stale env snapshot on method
                    // exit and drop those writes (advent2010-day14).
                    | OpCode::Say(_)
                    | OpCode::Put(_)
                    | OpCode::Print(_)
                    | OpCode::Note(_)
            );
        }
        // `s///` / `tr///` write the topic without naming it, so a block
        // `{ s/a/b/ }` called on a variable must alias `$_` to it just as
        // `{ $_ = ... }` does (List::MoreUtils `apply`).
        if !self.writes_topic && matches!(op, OpCode::Subst { .. } | OpCode::Transliterate { .. }) {
            self.writes_topic = true;
        }
        if !self.writes_topic
            && let Some(idx) = self.op_name_write_const_idx(&op)
            && let Some(ValueView::Str(name)) = self.constants.get(idx as usize).map(Value::view)
            && name.as_ref() == "_"
        {
            self.writes_topic = true;
        }
        // A body that only writes them (`{ @_[0] = 3 }`) uses its own `@_` and
        // `%_` just as one that reads them does.
        if !(self.reads_args_array && self.reads_args_hash)
            && let OpCode::IndexAssignExprNamed { name_idx: idx, .. }
            | OpCode::IndexAssignLocal { name_idx: idx, .. }
            | OpCode::IndexAssignExprNested { name_idx: idx, .. }
            | OpCode::IndexAssignDeepNested { name_idx: idx, .. }
            | OpCode::SetGlobal(idx, _) = &op
            && let Some(ValueView::Str(name)) = self.constants.get(*idx as usize).map(Value::view)
        {
            self.reads_args_array |= name.as_str() == "@_";
            self.reads_args_hash |= name.as_str() == "%_";
        }
        // NOTE the sigil: `GetArrayVar`'s constant is the SIGILED name `"@_"`,
        // unlike the topic, whose env key is a bare `"_"` (which is exactly the
        // trap `AGENTS.md`'s debugging section records — do not guess the key).
        if !self.reads_args_array
            && let OpCode::GetArrayVar(idx) = &op
            && let Some(ValueView::Str(name)) = self.constants.get(*idx as usize).map(Value::view)
            && matches!(name.as_str(), "@_" | "_")
        {
            self.reads_args_array = true;
        }
        if !self.reads_args_hash
            && let OpCode::GetHashVar(idx) = &op
            && let Some(ValueView::Str(name)) = self.constants.get(*idx as usize).map(Value::view)
            && matches!(name.as_str(), "%_" | "_")
        {
            self.reads_args_hash = true;
        }
        if !self.has_env_writes {
            self.has_env_writes = matches!(
                op,
                OpCode::GetScalarContainer { .. }
                    // A smartmatch updates the implicit match state (`$/`,
                    // numeric captures, and named captures) in the env. This
                    // matters even for a 0-local routine: its capture reset
                    // must execute in a scoped overlay rather than removing a
                    // caller's named-capture key directly.
                    | OpCode::SmartMatchExpr { .. }
                    | OpCode::SetGlobal(..)
                    | OpCode::SetUpvalue { .. }
                    | OpCode::SetGlobalRaw { .. }
                    | OpCode::SetCallTemp(_)
                    | OpCode::AssignExpr(..)
                    | OpCode::TopicDotAssign(_)
                    | OpCode::AssignExprLocal(_)
                    | OpCode::AtomicCompoundVar { .. }
                    | OpCode::IndexAssignExprNamed { .. }
                    | OpCode::IndexAssignLocal { .. }
                    | OpCode::IndexAssignExprNested { .. }
                    | OpCode::IndexAssignDeepNested { .. }
                    | OpCode::IndexAssignGeneric { .. }
                    | OpCode::IndexAssignPseudoStashNamed { .. }
                    | OpCode::IndexAssignPseudoStashKeyed { .. }
                    | OpCode::IndexElemAutoviv { .. }
                    | OpCode::PostIncrement(..)
                    | OpCode::PostDecrement(..)
                    | OpCode::PostIncrementIndex(..)
                    | OpCode::PostDecrementIndex(..)
                    | OpCode::PreIncrement(..)
                    | OpCode::PreDecrement(..)
                    | OpCode::PreIncrementIndex(..)
                    | OpCode::PreDecrementIndex(..)
                    | OpCode::MultiDimIndexAssign { .. }
                    | OpCode::MultiDimIndexAssignNested { .. }
                    | OpCode::MultiDimIndexAssignGeneric { .. }
                    | OpCode::CallFunc { .. }
                    | OpCode::CallFuncNamed { .. }
                    | OpCode::CallMethod { .. }
                    | OpCode::CallMethodMut { .. }
                    | OpCode::CallMethodDynamic { .. }
                    | OpCode::CallMethodDynamicMut { .. }
                    | OpCode::HyperMethodCall { .. }
                    | OpCode::HyperMethodCallDynamic { .. }
                    | OpCode::BlockScope { .. }
                    | OpCode::BlockLocalScope { .. }
                    | OpCode::RegisterDecl(_)
                    | OpCode::RegisterEnum(_)
                    | OpCode::RegisterEnumShell { .. }
                    | OpCode::RegisterPackage { .. }
                    | OpCode::RegisterPackageMy { .. }
                    | OpCode::DeclareRequireStub { .. }
            );
        }
        // Peephole (ADR-0006 §2.3): a `my $x = <expr>` declaration always ends in
        // `MarkExplicitInitializerContext; MarkVarDeclContext; SetLocal(slot)` —
        // two dispatches whose only effect is to set two flags the `SetLocal` body
        // reads and clears. Fuse them into one instruction.
        //
        // Safe because the fusion only ever rewrites markers this `emit()` just
        // appended, with nothing in between: no jump can target the middle of the
        // pair (a target is only ever recorded at the tail *between* statements,
        // and the three ops are emitted back-to-back), and a jump landing on the
        // first marker lands on the fused instruction instead, which does exactly
        // what falling through the pair into `SetLocal` did.
        if let OpCode::SetLocal(slot) = op
            && let Some(fused) = self.fuse_decl_markers(slot)
        {
            return fused;
        }
        // Same peephole for the METAOP_ASSIGN identity seed: `$i += 1` on a local
        // compiles to `GetLocal(slot); MetaAssignIdentity(Zero); ...`, and the two
        // are always emitted back-to-back by `compile_expr_unary`, so no jump can
        // target the second one.
        if let OpCode::MetaAssignIdentity(identity) = op
            && let Some(OpCode::GetLocal(slot)) = self.ops.last()
        {
            let slot = *slot;
            let idx = self.ops.len() - 1;
            self.ops[idx] = OpCode::GetLocalMetaAssign { slot, identity };
            return idx;
        }
        let idx = self.ops.len();
        self.ops.push(op);
        self.op_lines.push(self.emit_line);
        idx
    }

    /// Replace a just-emitted trailing declaration-marker run with the fused
    /// `SetLocalDecl`. Returns the index of the fused instruction, or `None` when
    /// the tail is not a declaration (an ordinary assignment `$x = 1`).
    fn fuse_decl_markers(&mut self, slot: u32) -> Option<usize> {
        let n = self.ops.len();
        if n == 0 || !matches!(self.ops[n - 1], OpCode::MarkVarDeclContext) {
            return None;
        }
        let explicit_init =
            n >= 2 && matches!(self.ops[n - 2], OpCode::MarkExplicitInitializerContext);
        let keep = if explicit_init { n - 2 } else { n - 1 };
        let typechecked = keep > 0
            && matches!(
                self.ops[keep - 1],
                OpCode::TypeCheck(..) | OpCode::TypeCheckBind(..) | OpCode::TypeCheckParam(..)
            );
        self.ops.truncate(keep);
        self.op_lines.truncate(keep);
        let idx = self.ops.len();
        self.ops.push(OpCode::SetLocalDecl {
            slot,
            explicit_init,
            typechecked,
        });
        self.op_lines.push(self.emit_line);
        Some(idx)
    }

    /// Attach `line` to every op emitted from now on (the compile-time half of
    /// the ip -> line table). Called for the `Stmt::SetLine` marker the parser
    /// inserts before each statement, and once at a sub/block body's start so
    /// its prologue ops carry the declaration line.
    pub fn set_emit_line(&mut self, line: i64) {
        self.emit_line = u32::try_from(line)
            .ok()
            .filter(|line| line & Self::BARE_ARGS_SITE == 0)
            .unwrap_or(0);
    }

    /// The source line of the instruction at `ip`, or `None` when this chunk has
    /// no line information for it (a hand-built chunk, or a prologue emitted
    /// before any line marker). `None` means "leave the current line alone" —
    /// never report line 0.
    #[inline]
    pub fn line_at(&self, ip: usize) -> Option<i64> {
        self.line_and_bare_args_at(ip).0
    }

    /// The bits of an [`Self::op_lines`] entry that hold the [`BareArgs`] of a
    /// method or code-value call, the twin of
    /// [`StaticArgTypes::with_bare_args`] (#23118).
    const BARE_POSITIONALS_SITE: u32 = 1 << 31;
    const BARE_NAMEDS_SITE: u32 = 1 << 30;
    const BARE_ARGS_SITE: u32 = Self::BARE_POSITIONALS_SITE | Self::BARE_NAMEDS_SITE;

    /// Record `bare` on the instruction just emitted, a method or code-value
    /// call.
    // Cost: O(1).
    pub fn mark_last_op_bare_args_site(&mut self, bare: BareArgs) {
        if let Some(entry) = self.op_lines.last_mut() {
            if bare.positional {
                *entry |= Self::BARE_POSITIONALS_SITE;
            }
            if bare.named {
                *entry |= Self::BARE_NAMEDS_SITE;
            }
        }
    }

    /// [`Self::line_at`], and the [`BareArgs`] recorded on the instruction.
    // Cost: O(1).
    #[inline]
    pub fn line_and_bare_args_at(&self, ip: usize) -> (Option<i64>, BareArgs) {
        let entry = self.op_lines.get(ip).copied().unwrap_or(0);
        let line = entry & !Self::BARE_ARGS_SITE;
        (
            (line != 0).then_some(i64::from(line)),
            BareArgs {
                positional: entry & Self::BARE_POSITIONALS_SITE != 0,
                named: entry & Self::BARE_NAMEDS_SITE != 0,
            },
        )
    }

    /// [`Self::line_at`] with the file those lines belong to — the full source
    /// location of the instruction at `ip`, answerable from `(chunk, ip)` alone
    /// (ADR-0106 Slice 0).
    ///
    /// `None` when either half is missing: a chunk with no
    /// [`Self::source_file`] (built outside a compile), or an ip with no line
    /// (a prologue emitted before the first line marker). `line_at`'s
    /// "0 means leave the current line alone" rule is unchanged, and this never
    /// reports line 0.
    #[inline]
    pub fn location_at(&self, ip: usize) -> Option<(Symbol, u32)> {
        let file = self.source_file?;
        let line = self.line_at(ip)?;
        Some((file, u32::try_from(line).ok()?))
    }

    /// Give this chunk — and every chunk nested in it — a source file, for the
    /// compiles that learn theirs only after the fact.
    ///
    /// Almost every chunk is stamped at construction from the ambient
    /// [`crate::unit_source_file`] guard, so this is the exception path: a
    /// nested named sub is compiled as part of its enclosing routine and gets
    /// its unit metadata when the enclosing definition becomes known
    /// ([`CompiledFunction::stamp_source_file`], which calls this).
    ///
    /// A chunk that already names a unit is left alone, *and* so is everything
    /// under it: the ambient guard stamps everything one compile produces
    /// together, so a stamped parent cannot have an unstamped child. Returns
    /// whether anything changed. Stopping at the first stamped chunk is what
    /// keeps this free — descending unconditionally would `Arc::make_mut`
    /// (and so deep-clone) every shared nested body on every registration.
    pub fn stamp_source_file(&mut self, file: Symbol) -> bool {
        if self.source_file.is_some() {
            return false;
        }
        self.source_file = Some(file);
        for nested in &mut self.closure_compiled_codes {
            Arc::make_mut(nested).stamp_source_file(file);
        }
        if let Some(nested_fns) = &mut self.compiled_fns {
            Arc::make_mut(nested_fns).stamp_code_source_file(file);
        }
        true
    }

    /// Patch a jump instruction at `idx` to point to the current position.
    pub fn patch_jump(&mut self, idx: usize) {
        let target = self.ops.len() as i32;
        match &mut self.ops[idx] {
            OpCode::Jump(offset)
            | OpCode::JumpIfFalse(offset)
            | OpCode::JumpIfTrue(offset)
            | OpCode::JumpIfNotNil(offset)
            | OpCode::JumpIfNotRole(_, offset) => {
                *offset = target;
            }
            _ => panic!("patch_jump on non-jump opcode"),
        }
    }

    /// Patch a jump instruction at `idx` to point to the given `target` position.
    pub fn patch_jump_to(&mut self, idx: usize, target: usize) {
        let target = target as i32;
        match &mut self.ops[idx] {
            OpCode::Jump(offset)
            | OpCode::JumpIfFalse(offset)
            | OpCode::JumpIfTrue(offset)
            | OpCode::JumpIfNotNil(offset) => {
                *offset = target;
            }
            _ => panic!("patch_jump_to on non-jump opcode"),
        }
    }

    pub fn current_pos(&self) -> usize {
        self.ops.len()
    }

    /// Patch the body_end field of a loop opcode.
    pub fn patch_loop_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::WhileLoop { body_end, .. } => *body_end = target,
            OpCode::ForLoop(spec) => spec.body_end = target,
            OpCode::CStyleLoop { body_end, .. } => *body_end = target,
            OpCode::RepeatLoop { body_end, .. } => *body_end = target,
            OpCode::BlockScope { end, .. } => *end = target,
            _ => panic!("patch_loop_end on non-loop opcode"),
        }
    }

    pub fn patch_block_local_body_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::BlockLocalScope { body_end, .. } => *body_end = target,
            _ => panic!("patch_block_local_body_end on non-BlockLocalScope opcode"),
        }
    }

    pub fn patch_succeed_barrier_body_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::SucceedBarrier { body_end, .. } => *body_end = target,
            _ => panic!("patch_succeed_barrier_body_end on non-SucceedBarrier opcode"),
        }
    }

    /// Set where the in-place body of the `ProtectRegion` at `idx` ends.
    // Cost: O(1).
    pub fn patch_protect_region_body_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        let op = self.ops.get_mut(idx);
        debug_assert!(matches!(op, Some(OpCode::ProtectRegion { .. })));
        if let Some(OpCode::ProtectRegion { body_end, .. }) = op {
            *body_end = target;
        }
    }

    /// Set where the ordinary call of the `ProtectRegion` at `idx` ends.
    // Cost: O(1).
    pub fn patch_protect_region_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        let op = self.ops.get_mut(idx);
        debug_assert!(matches!(op, Some(OpCode::ProtectRegion { .. })));
        if let Some(OpCode::ProtectRegion { end, .. }) = op {
            *end = target;
        }
    }

    pub fn patch_reset_state_locals_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::ResetStateLocals { body_end } => *body_end = target,
            _ => panic!("patch_reset_state_locals_end on non-ResetStateLocals opcode"),
        }
    }

    pub fn patch_block_pre_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::BlockScope { pre_end, .. } => *pre_end = target,
            _ => panic!("patch_block_pre_end on non-BlockScope opcode"),
        }
    }

    pub fn patch_block_enter_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::BlockScope { enter_end, .. } => *enter_end = target,
            _ => panic!("patch_block_enter_end on non-BlockScope opcode"),
        }
    }

    pub fn patch_block_body_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::BlockScope { body_end, .. } => *body_end = target,
            _ => panic!("patch_block_body_end on non-BlockScope opcode"),
        }
    }

    pub fn patch_block_keep_start(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::BlockScope { keep_start, .. } => *keep_start = target,
            _ => panic!("patch_block_keep_start on non-BlockScope opcode"),
        }
    }

    pub fn patch_block_undo_start(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::BlockScope { undo_start, .. } => *undo_start = target,
            _ => panic!("patch_block_undo_start on non-BlockScope opcode"),
        }
    }

    pub fn patch_block_post_start(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::BlockScope { post_start, .. } => *post_start = target,
            _ => panic!("patch_block_post_start on non-BlockScope opcode"),
        }
    }

    pub fn patch_leave_guard_next(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::LeaveGuard { next, .. } => *next = target,
            _ => panic!("patch_leave_guard_next on non-LeaveGuard opcode"),
        }
    }

    pub fn patch_repeat_cond_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::RepeatLoop { cond_end, .. } => *cond_end = target,
            _ => panic!("patch_repeat_cond_end on non-RepeatLoop opcode"),
        }
    }

    /// Put the identity of the routine candidate this code is the body of on
    /// its `once` sites.
    // Cost: O(n) in the ops of a body that holds a `once`, else O(1).
    pub fn mark_once_sites(&mut self, candidate_of: impl FnOnce() -> u64) {
        if !self.has_once {
            return;
        }
        let id = candidate_of();
        for op in &mut self.ops {
            if let OpCode::OnceExpr { candidate, .. } = op {
                *candidate = id;
            }
        }
    }

    pub fn patch_body_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::Given { body_end, .. } => *body_end = target,
            OpCode::When { body_end, .. } => *body_end = target,
            OpCode::Default { body_end, .. } => *body_end = target,
            OpCode::PackageScope { body_end, .. } => *body_end = target,
            OpCode::DoBlockExpr { body_end, .. } => *body_end = target,
            OpCode::OnceExpr { body_end, .. } => *body_end = target,
            OpCode::BlockOnceExpr { body_end, .. } => *body_end = target,
            OpCode::FirstPhaser { body_end } => *body_end = target,
            OpCode::BeginOnceExpr { body_end, .. } => *body_end = target,
            OpCode::DoGivenExpr { body_end, .. } => *body_end = target,
            OpCode::ReactScope { body_end, .. } => *body_end = target,
            _ => panic!("patch_body_end on opcode without body_end"),
        }
    }

    pub fn patch_smart_match_rhs_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::SmartMatchExpr { rhs_end, .. } => *rhs_end = target,
            _ => panic!("patch_smart_match_rhs_end on non-SmartMatchExpr opcode"),
        }
    }

    pub fn patch_flip_flop_lhs_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::FlipFlopExpr { lhs_end, .. } => *lhs_end = target,
            _ => panic!("patch_flip_flop_lhs_end on non-FlipFlopExpr opcode"),
        }
    }

    pub fn patch_flip_flop_rhs_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::FlipFlopExpr { rhs_end, .. } => *rhs_end = target,
            _ => panic!("patch_flip_flop_rhs_end on non-FlipFlopExpr opcode"),
        }
    }

    pub fn patch_let_block_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::LetBlock { body_end, .. } => *body_end = target,
            _ => panic!("patch_let_block_end on non-LetBlock opcode"),
        }
    }

    pub fn patch_loop_exit_guard(&mut self, idx: usize, field: LoopExitGuardField) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::LoopExitGuard {
                body_end,
                exit_start,
                end,
                ..
            } => match field {
                LoopExitGuardField::BodyEnd => *body_end = target,
                LoopExitGuardField::ExitStart => *exit_start = target,
                LoopExitGuardField::End => *end = target,
            },
            _ => panic!("patch_loop_exit_guard on non-LoopExitGuard opcode"),
        }
    }

    pub fn patch_routine_scope_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::RoutineScope { body_end } => *body_end = target,
            _ => panic!("patch_routine_scope_end on non-RoutineScope opcode"),
        }
    }

    pub fn patch_import_scope_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::ImportScope { body_end, .. } => *body_end = target,
            _ => panic!("patch_import_scope_end on non-ImportScope opcode"),
        }
    }

    pub fn patch_try_catch_start(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::TryCatch { catch_start, .. } => *catch_start = target,
            _ => panic!("patch_try_catch_start on non-TryCatch opcode"),
        }
    }

    pub fn patch_try_body_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::TryCatch { body_end, .. } => *body_end = target,
            _ => panic!("patch_try_body_end on non-TryCatch opcode"),
        }
    }

    pub fn patch_try_control_start(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::TryCatch { control_start, .. } => *control_start = target,
            _ => panic!("patch_try_control_start on non-TryCatch opcode"),
        }
    }

    pub fn patch_while_cond_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::WhileLoop { cond_end, .. } => *cond_end = target,
            _ => panic!("patch_while_cond_end on non-WhileLoop opcode"),
        }
    }

    pub fn patch_cstyle_cond_end(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::CStyleLoop { cond_end, .. } => *cond_end = target,
            _ => panic!("patch_cstyle_cond_end on non-CStyleLoop opcode"),
        }
    }

    pub fn patch_cstyle_step_start(&mut self, idx: usize) {
        let target = self.ops.len() as u32;
        match &mut self.ops[idx] {
            OpCode::CStyleLoop { step_start, .. } => *step_start = target,
            _ => panic!("patch_cstyle_step_start on non-CStyleLoop opcode"),
        }
    }

    /// Intern `value` into the constant pool, sharing the slot of an identical
    /// scalar constant already in it (ADR-0006 §2.4). The compiler pushes the
    /// same name/literal from many emit sites (a method name string per call
    /// site, `Value::NIL` per implicit return, ...), so the pool is heavily
    /// duplicated without this.
    ///
    /// Values with an observable identity (containers, Instances, Regex, ...)
    /// get no key and always take a fresh slot.
    /// Intern a lowered reduction operator into this chunk's typed table and
    /// return its [`OpCode::Reduction`] operand.
    ///
    /// The only way to give a `Reduction` its operator: an operator spelling
    /// cannot reach the VM as a constant-pool string, so a new statically
    /// spelled reduction form has to extend
    /// [`crate::compiled_operator::ReductionSpec::lower`] first.
    pub fn add_reduction_spec(&mut self, spec: crate::compiled_operator::ReductionSpec) -> u32 {
        if let Some(idx) = self.reduction_specs.iter().position(|s| *s == spec) {
            return idx as u32;
        }
        let idx = self.reduction_specs.len() as u32;
        self.reduction_specs.push(spec);
        idx
    }

    /// The lowered operator [`OpCode::Reduction`]'s operand selects.
    pub fn reduction_spec(&self, idx: u32) -> crate::compiled_operator::ReductionSpec {
        self.reduction_specs[idx as usize]
    }

    pub fn add_constant(&mut self, value: Value) -> u32 {
        // Every `%_` reference -- a read, an index, a `|%_` flatten, a store --
        // reaches the constant pool as a variable-name string spelling `%_`
        // (possibly package-qualified), so one substring test over the strings
        // this code interns is a complete, conservative detector. A source
        // literal that merely *contains* `%_` trips it too; that is a harmless
        // false positive.
        if !self.may_observe_named_slurpy
            && let ValueView::Str(s) = value.view()
            && crate::ascii_scan::has_ascii(&s, "%_")
        {
            self.may_observe_named_slurpy = true;
        }
        if !compile_latches::dispatcher_settled()
            && let ValueView::Str(s) = value.view()
        {
            note_dispatcher_mention(&s);
        }
        let Some(key) = ConstKey::of(&value) else {
            let idx = self.constants.len() as u32;
            self.push_const_sym(&value);
            self.constants.push(value);
            crate::const_pool_stats::record_const_add(false);
            return idx;
        };
        if let Some(&idx) = self.const_index.get(&key) {
            crate::const_pool_stats::record_const_add(true);
            return idx;
        }
        let idx = self.constants.len() as u32;
        self.push_const_sym(&value);
        self.constants.push(value);
        self.const_index.insert(key, idx);
        crate::const_pool_stats::record_const_add(false);
        idx
    }

    /// Append `value` as a constant of its own, never shared with an equal
    /// one: a mainline block's call sites of its frame-lexical routine are
    /// told from the chunk's other sites of the same name by their constant
    /// index (ADR-20766, [`Self::block_lexical_routines`]).
    // Cost: O(1).
    pub fn add_unshared_constant(&mut self, value: Value) -> u32 {
        let idx = self.constants.len() as u32;
        self.push_const_sym(&value);
        self.constants.push(value);
        idx
    }

    /// Extend `const_syms` for a constant about to be appended, so the table
    /// stays index-aligned with `constants`.
    ///
    /// Only a chunk that has already finalized has a table to extend; before
    /// then it is empty and `compute_const_syms` will fill it in one pass. This
    /// matters for a chunk patched after finalize (a runtime-built body gaining
    /// a constant): without it that slot would sit past the table's end and
    /// re-intern on every access, which is the cost the table exists to avoid.
    fn push_const_sym(&mut self, value: &Value) {
        if self.const_syms.is_empty() {
            return;
        }
        self.const_syms.push(match value.view() {
            ValueView::Str(s) => Some(Symbol::intern(s.as_str())),
            _ => None,
        });
    }

    /// Register a `CallFuncNamed` site's out-of-band named-arg spec, returning
    /// the index the op carries as `spec_idx`.
    pub fn add_named_arg_spec(&mut self, spec: NamedArgsSpec) -> u32 {
        let idx = self.named_arg_specs.len() as u32;
        self.named_arg_specs.push(Arc::new(spec));
        idx
    }

    pub fn add_stmt(&mut self, stmt: Stmt) -> u32 {
        let idx = self.stmt_pool.len() as u32;
        self.stmt_pool.push(stmt);
        idx
    }

    /// Record a sub declaration plan. `name_chunk` and `trait_arg_chunks` are the
    /// compiled declaration-time expressions the compiler lowered for this site
    /// (ADR-0019 C5); `trait_arg_chunks` is index-aligned with the declaration's
    /// `custom_traits`.
    pub fn add_sub_decl_plan(
        &mut self,
        stmt: &Stmt,
        name_chunk: Option<CompiledDeclExpr>,
        trait_args: Vec<Option<DeclTraitArg>>,
        pass: crate::ast::DeclPass,
        is_definite_return_value: Option<bool>,
    ) -> u32 {
        let Stmt::SubDecl {
            name,
            name_expr,
            params,
            param_defs,
            return_type,
            associativity,
            signature_alternates,
            body,
            multi,
            is_rw,
            is_raw,
            is_export,
            export_tags,
            is_test_assertion,
            is_hidden_from_backtrace,
            supersede,
            scope,
            custom_traits,
            spans,
            ..
        } = stmt
        else {
            panic!("add_sub_decl_plan expects SubDecl");
        };
        let outer_args = spans.as_ref().map(|s| s.outer_args).unwrap_or_default();
        let routine_metadata = compiled_routine_metadata(
            params,
            param_defs,
            body,
            is_definite_return_value,
            *is_rw,
            *is_raw,
            outer_args,
        );
        let fingerprint = name_expr.is_none().then(|| {
            // The metadata already hashed this body; its fingerprint is the one
            // wanted here unless implicit `@_`/`%_` params were appended to the
            // copy of `param_defs` it hashed (the only way the two differ).
            let body_fingerprint =
                if routine_metadata.effective_param_defs.len() == param_defs.len() {
                    routine_metadata.body_fingerprint
                } else {
                    crate::ast::function_body_fingerprint(params, param_defs, body)
                };
            crate::ast::sub_registration_fingerprint_from(
                body_fingerprint,
                return_type.as_ref(),
                *multi,
                *is_rw,
                *is_raw,
            )
        });
        let alternate_metadata = signature_alternates
            .iter()
            .map(|(alt_params, alt_param_defs)| {
                compiled_routine_metadata(
                    alt_params,
                    alt_param_defs,
                    body,
                    is_definite_return_value,
                    *is_rw,
                    *is_raw,
                    outer_args,
                )
            })
            .collect();
        debug_assert_eq!(name_chunk.is_some(), name_expr.is_some());
        let plan_traits = zip_decl_trait_args(custom_traits, trait_args);
        let plan_idx = self.sub_decl_plans.len() as u32;
        self.sub_decl_plans.push(CompiledSubDeclPlan {
            name: *name,
            name_chunk,
            params: Arc::new(params.clone()),
            param_defs: Arc::new(param_defs.clone()),
            return_type: return_type.clone(),
            associativity: associativity.clone(),
            signature_alternates: signature_alternates.clone(),
            alternate_metadata,
            compiled_routine_keys: Vec::new(),
            frame_lexical: None,
            frame_lexical_value: false,
            block_operator_set: None,
            mainline_block: false,
            free_var_decl_slots: Vec::new(),
            hoist_seed_slots: Vec::new(),
            static_view_slots: Vec::new(),
            own_scope_decl_slots: Vec::new(),
            lexsub_free_aliases: Vec::new(),
            multi: *multi,
            is_rw: *is_rw,
            is_raw: *is_raw,
            is_export: *is_export,
            export_tags: export_tags.clone(),
            is_test_assertion: *is_test_assertion,
            is_hidden_from_backtrace: *is_hidden_from_backtrace,
            supersede: *supersede,
            scope: *scope,
            custom_traits: plan_traits,
            pass,
            fingerprint,
            routine_metadata,
            site: spans.as_ref().map(|spans| spans.site).unwrap_or_default(),
        });
        let idx = self.decl_plans.len() as u32;
        self.decl_plans.push(CompiledDeclPlanRef::Sub(plan_idx));
        idx
    }

    /// Record a `proto sub`/`proto method` declaration plan (ADR-0019 C8).
    /// `compiled_routine_key` starts `None`; the caller compiles the
    /// `{*}`-rewritten body separately (mirroring `add_sub_decl_plan` +
    /// `set_sub_decl_compiled_routine_keys`) and attaches it with
    /// [`Self::set_proto_decl_compiled_routine_key`].
    /// Record a `proto token`/`proto rule` LTM marker (ADR-0019 C8). Unlike
    /// `add_proto_decl_plan`, there is no body or trait to lower — only the
    /// name and the signature (whose `$*` parameters bind for the candidates).
    pub fn add_proto_token_decl_plan(&mut self, name: Symbol, param_defs: &[ParamDef]) -> u32 {
        let plan_idx = self.proto_token_plans.len() as u32;
        self.proto_token_plans.push((name, param_defs.to_vec()));
        let idx = self.decl_plans.len() as u32;
        self.decl_plans
            .push(CompiledDeclPlanRef::ProtoToken(plan_idx));
        idx
    }

    /// Record a `token`/`rule` declaration plan (ADR-0019 F7). `raw_body` stays
    /// an opaque payload — a token/rule body is never bytecode-compiled, that
    /// stays interpreter-executed by ADR-0009's own design — mirroring
    /// `add_proto_decl_plan`'s `legacy_body` precedent for the same reason.
    /// `source_line` is the caller's `last_source_line` at the point this
    /// top-level declaration compiles (the `SetLine` marker the parser always
    /// emits right before it), feeding `Code.line`/`Code.file`. `regex_captures`
    /// is the caller's (`Compiler::compile_stmt`) resolution of the
    /// declaration's own closure captures — see
    /// [`CompiledTokenDeclPlan::regex_captures`].
    pub fn add_token_decl_plan(
        &mut self,
        stmt: &Stmt,
        source_line: Option<i64>,
        regex_captures: Option<std::sync::Arc<Vec<(Symbol, u32)>>>,
    ) -> u32 {
        let plan_idx = self.token_decl_plans.len() as u32;
        self.token_decl_plans
            .push(build_token_decl_plan(stmt, source_line, regex_captures));
        let idx = self.decl_plans.len() as u32;
        self.decl_plans.push(CompiledDeclPlanRef::Token(plan_idx));
        idx
    }

    pub fn set_proto_decl_compiled_routine_key(&mut self, decl_idx: u32, key: Option<Symbol>) {
        let Some(CompiledDeclPlanRef::Proto(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            panic!("declaration plan is not a proto");
        };
        self.proto_decl_plans[*plan_idx as usize].compiled_routine_key = key;
    }

    /// The declaration-site fingerprint recorded for a sub plan, absent when the
    /// declaration's name is resolved at runtime (`sub ::($name)`).
    pub fn sub_decl_plan_fingerprint(&self, decl_idx: u32) -> Option<u64> {
        let Some(CompiledDeclPlanRef::Sub(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            return None;
        };
        self.sub_decl_plans[*plan_idx as usize].fingerprint
    }

    /// Record on the source-order plan `decl_idx` the fingerprints of its
    /// hoisted twin `twin_idx` (see [`crate::ast::DeclPass::hoisted_twin`]).
    // Cost: O(1).
    pub fn set_sub_decl_hoisted_twin(&mut self, decl_idx: u32, twin_idx: u32) {
        let (Some(CompiledDeclPlanRef::Sub(plan_idx)), Some(CompiledDeclPlanRef::Sub(twin_plan))) = (
            self.decl_plans.get(decl_idx as usize),
            self.decl_plans.get(twin_idx as usize),
        ) else {
            panic!("declaration plan is not a sub");
        };
        let twin = &self.sub_decl_plans[*twin_plan as usize];
        let (fingerprint, body) = (twin.fingerprint, twin.routine_metadata.body_fingerprint);
        let pass = &mut self.sub_decl_plans[*plan_idx as usize].pass;
        pass.hoisted_twin = fingerprint;
        pass.hoisted_twin_body = Some(body);
    }

    pub fn set_sub_decl_compiled_routine_keys(&mut self, decl_idx: u32, keys: Vec<Symbol>) {
        let Some(CompiledDeclPlanRef::Sub(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            panic!("declaration plan is not a sub");
        };
        self.sub_decl_plans[*plan_idx as usize].compiled_routine_keys = keys;
    }

    /// Companion of [`Self::set_sub_decl_compiled_routine_keys`] for the
    /// declaring frame's slot bake (see `CompiledSubDeclPlan::free_var_decl_slots`).
    pub fn set_sub_decl_free_var_decl_slots(&mut self, decl_idx: u32, slots: Vec<(Symbol, u32)>) {
        let Some(CompiledDeclPlanRef::Sub(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            panic!("declaration plan is not a sub");
        };
        self.sub_decl_plans[*plan_idx as usize].free_var_decl_slots = slots;
    }

    /// Set a sub plan's `CompiledSubDeclPlan::static_view_slots`.
    pub fn set_sub_decl_static_view_slots(&mut self, decl_idx: u32, slots: Vec<(Symbol, u32)>) {
        let Some(CompiledDeclPlanRef::Sub(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            panic!("declaration plan is not a sub");
        };
        self.sub_decl_plans[*plan_idx as usize].static_view_slots = slots;
    }

    /// Set a hoisted sub plan's `CompiledSubDeclPlan::hoist_seed_slots`.
    pub fn set_sub_decl_hoist_seed_slots(&mut self, decl_idx: u32, slots: Vec<u32>) {
        let Some(CompiledDeclPlanRef::Sub(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            panic!("declaration plan is not a sub");
        };
        self.sub_decl_plans[*plan_idx as usize].hoist_seed_slots = slots;
    }

    /// Set an in-sequence sub plan's `CompiledSubDeclPlan::own_scope_decl_slots`.
    pub fn set_sub_decl_own_scope_decl_slots(&mut self, decl_idx: u32, slots: Vec<u32>) {
        let Some(CompiledDeclPlanRef::Sub(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            panic!("declaration plan is not a sub");
        };
        self.sub_decl_plans[*plan_idx as usize].own_scope_decl_slots = slots;
    }

    /// Companion of [`Self::set_sub_decl_free_var_decl_slots`] for the
    /// per-activation free-variable aliases of a routine-nested sub
    /// (see `CompiledSubDeclPlan::lexsub_free_aliases`).
    pub fn set_sub_decl_lexsub_free_aliases(
        &mut self,
        decl_idx: u32,
        aliases: Vec<LexSubFreeAlias>,
    ) {
        let Some(CompiledDeclPlanRef::Sub(plan_idx)) = self.decl_plans.get(decl_idx as usize)
        else {
            panic!("declaration plan is not a sub");
        };
        self.sub_decl_plans[*plan_idx as usize].lexsub_free_aliases = aliases;
    }

    #[allow(clippy::too_many_arguments)]
    pub fn add_class_decl_plan(
        &mut self,
        stmt: &Stmt,
        name_is_prequalified: bool,
        name_chunk: Option<CompiledDeclExpr>,
        trait_args: Vec<Option<DeclTraitArg>>,
        attr_decls: Vec<(Symbol, CompiledAttrDecl)>,
        method_name_chunks: Vec<Option<CompiledDeclExpr>>,
        parent_arg_chunks: Vec<(String, Vec<DeclTraitArg>)>,
        method_compiled_keys: Vec<Option<Symbol>>,
        method_outer_lexical_slots: Vec<(Symbol, u32)>,
        body_plan: Vec<ClassBodyOp>,
        pass: crate::ast::DeclPass,
    ) -> u32 {
        let Stmt::ClassDecl {
            name,
            name_expr,
            parents,
            class_is_rw,
            is_hidden,
            is_lexical,
            hidden_parents,
            does_parents,
            repr,
            body,
            language_version,
            custom_traits,
            decl_id,
            body_parents,
            is_native,
            is_grammar,
            implicit_grammar_parent,
            export_tags,
            marks,
            ..
        } = stmt
        else {
            panic!("add_class_decl_plan expects ClassDecl");
        };
        debug_assert_eq!(name_chunk.is_some(), name_expr.is_some());
        let plan_traits = zip_decl_trait_args(custom_traits, trait_args);
        let is_stub = is_stub_routine_body(body);
        let trusts = body
            .iter()
            .filter_map(|s| match s {
                Stmt::TrustsDecl { name } => Some(*name),
                _ => None,
            })
            .collect();
        let own_attribute_names = class_own_attribute_names(body);
        let declared_static_names = class_declared_static_names(body);
        let nested_decl_names = class_nested_decl_names(body);
        let method_outer_lexical_slots =
            outer_lexical_slots_unshadowed(method_outer_lexical_slots, &declared_static_names);
        let body_bind_source_slots = body_bind_source_slots(
            body_plan.iter().filter_map(|op| match op {
                ClassBodyOp::Other { raw, .. } => Some(raw),
                _ => None,
            }),
            &method_outer_lexical_slots,
        );
        let mut method_decls = compile_method_decls(body);
        // ADR-0019 D3-8a: attach each method's precomputed main-pass
        // bytecode key, position-aligned by the same flattened walk
        // `compile_method_decls` used to build `method_decls`.
        debug_assert_eq!(method_decls.len(), method_compiled_keys.len());
        for (decl, key) in method_decls.iter_mut().zip(method_compiled_keys) {
            decl.compiled_routine_key = key;
        }
        let plan_idx = self.class_decl_plans.len() as u32;
        self.class_decl_plans.push(CompiledClassDeclPlan {
            name: *name,
            name_is_prequalified,
            name_chunk,
            parents: parents.clone(),
            class_is_rw: *class_is_rw,
            is_hidden: *is_hidden,
            is_lexical: *is_lexical,
            hidden_parents: hidden_parents.clone(),
            does_parents: does_parents.clone(),
            body_parents: body_parents.clone(),
            repr: repr.clone(),
            is_native: *is_native,
            is_grammar: *is_grammar,
            implicit_grammar_parent: *implicit_grammar_parent,
            in_nested_scope: false,
            export_tags: export_tags.clone(),
            declarator: marks.declarator.clone(),
            parent_spellings: marks.parent_spellings.clone(),
            source_compound_name: marks.source_compound_name.clone(),
            language_version: language_version.clone(),
            custom_traits: plan_traits,
            pass,
            decl_id: *decl_id,
            is_stub,
            trusts,
            own_attribute_names,
            attr_decls,
            method_name_chunks,
            method_decls,
            method_outer_lexical_slots,
            body_bind_source_slots,
            declared_static_names,
            nested_decl_names,
            parent_arg_chunks,
            body_plan,
        });
        let idx = self.decl_plans.len() as u32;
        self.decl_plans.push(CompiledDeclPlanRef::Class(plan_idx));
        idx
    }

    #[allow(clippy::too_many_arguments)]
    pub fn add_role_decl_plan(
        &mut self,
        stmt: &Stmt,
        name_is_prequalified: bool,
        trait_args: Vec<Option<DeclTraitArg>>,
        attr_decls: Vec<(Symbol, CompiledAttrDecl)>,
        method_name_chunks: Vec<Option<CompiledDeclExpr>>,
        parent_ops: Vec<RoleParentOp>,
        method_compiled_keys: Vec<Option<Symbol>>,
        method_outer_lexical_slots: Vec<(Symbol, u32)>,
        deferred_body_ops: Vec<DeferredBodyOp>,
        pass: crate::ast::DeclPass,
    ) -> u32 {
        let Stmt::RoleDecl {
            spans: _,
            name,
            type_params,
            type_param_defs,
            is_export,
            export_tags,
            body,
            is_rw,
            is_lexical,
            language_version,
            custom_traits,
            decl_id,
            marks,
        } = stmt
        else {
            panic!("add_role_decl_plan expects RoleDecl");
        };
        let (own_attribute_names, body_used_modules, body_declared_types) = role_body_prescan(body);
        let method_outer_lexical_slots = outer_lexical_slots_unshadowed(
            method_outer_lexical_slots,
            &class_declared_static_names(body),
        );
        let mut method_decls = compile_method_decls(body);
        // ADR-0019 D3-8a: see `add_class_decl_plan`'s identical comment.
        debug_assert_eq!(method_decls.len(), method_compiled_keys.len());
        for (decl, key) in method_decls.iter_mut().zip(method_compiled_keys) {
            decl.compiled_routine_key = key;
        }
        let is_stub = role_body_is_stub(body);
        let our_scope_violation = crate::ast::role_our_scope::first_our_scoped_in_role(body)
            .map(crate::static_str::StaticStr);
        let body_plan = role_body_plan(body);
        let deferred_raw = || {
            body_plan.iter().filter_map(|op| match op {
                RoleBodyOp::Deferred { raw, .. } => Some(raw.as_ref()),
                _ => None,
            })
        };
        let mut body_bind_source_slots =
            body_bind_source_slots(deferred_raw(), &method_outer_lexical_slots);
        for slot in role_body_outer_refs::role_body_outer_ref_slots(
            deferred_raw(),
            &method_outer_lexical_slots,
        ) {
            if !body_bind_source_slots.contains(&slot) {
                body_bind_source_slots.push(slot);
            }
        }
        let plan_idx = self.role_decl_plans.len() as u32;
        self.role_decl_plans.push(CompiledRoleDeclPlan {
            name: *name,
            name_is_prequalified,
            type_params: type_params.clone(),
            type_param_defs: type_param_defs.clone(),
            is_export: *is_export,
            export_tags: export_tags.clone(),
            is_rw: *is_rw,
            is_lexical: *is_lexical,
            language_version: language_version.clone(),
            declarator: marks.declarator.clone(),
            source_compound_name: marks.source_compound_name.clone(),
            custom_traits: zip_decl_trait_args(custom_traits, trait_args),
            pass,
            own_attribute_names,
            body_used_modules,
            body_declared_types,
            attr_decls,
            method_outer_lexical_slots,
            method_name_chunks,
            method_decls,
            is_stub,
            our_scope_violation,
            parent_ops,
            body_plan,
            deferred_body_ops,
            body_bind_source_slots,
            role_id: crate::compile_session::next_role_id(),
            decl_id: *decl_id,
        });
        let idx = self.decl_plans.len() as u32;
        self.decl_plans.push(CompiledDeclPlanRef::Role(plan_idx));
        idx
    }
}

/// The compiled-functions table of a program (function key → compiled body).
/// `FxHashMap`: this map is probed on the light-call cache hit path of every
/// function call (ADR-0004 J4d), where std SipHash over the string key was a
/// measured ~5% of a recursion-heavy workload. The keys are internal,
/// compiler-generated strings, so HashDoS resistance buys nothing here.
///
/// Keyed by `Symbol` (S1b, docs/perf-callpath-scouting.md §3.1): the formatted
/// key strings are interned once at compile time, so a light-call cache hit
/// compares a `u32` symbol id instead of memcmp-ing a ~20-byte key string, and
/// the caches store the resolved key as a `Copy` `Symbol` (no per-entry `String`
/// allocation). The slow resolution path probes candidate keys via
/// `Symbol::lookup` (no interning of names that turn out not to exist), so a
/// missed probe never grows the global symbol table.
/// Values are `Arc`-shared so a running call can hold its own routine's
/// definition (the on-demand `callframe().code` object, `CodeFrame::Lazy`)
/// without deep-cloning the signature vectors on every entry, and so a table
/// clone is a refcount bump per entry rather than a copy of every body.
pub type CompiledFnMap =
    rustc_hash::FxHashMap<crate::symbol::Symbol, Arc<crate::compiled_lazy::LazyFn>>;

/// The table itself, wrapped so that it carries a **version token** (`id`).
///
/// The token is what makes the per-callsite inline cache (ADR-0066) sound. A
/// cache slot remembers the *address* of the `CompiledFunction` a call site
/// resolved to, which is only meaningful while (a) the map in hand is the very
/// same map instance the address was taken from, and (b) that map has not been
/// mutated since (a rehash moves every value). One monotonically increasing
/// `u64`, drawn from a process-global counter and re-drawn on every mutation,
/// answers both: ids are never reused, so `fns.id() == slot.fns_id` proves both
/// facts at once, in a single comparison and with no hashing.
///
/// `id() == 0` means "no identity yet" — the state of a freshly created, still
/// empty table. It never compares equal to a filled slot, so an empty scratch
/// table (`CompiledFns::default()`, of which the dispatch paths build several)
/// can never be mistaken for the program's real table.
///
/// Reads go through `Deref` to the underlying map. Mutation deliberately does
/// NOT (`DerefMut` is not implemented): every mutating entry point lives on
/// this type and re-draws the token, so no mutation can silently leave a stale
/// pointer validating.
#[derive(Debug, Default)]
pub struct CompiledFns {
    map: CompiledFnMap,
    id: u64,
}

impl CompiledFns {
    /// The current version token; 0 for a table that has never been mutated.
    #[inline]
    pub fn id(&self) -> u64 {
        self.id
    }

    fn next_id() -> u64 {
        static NEXT: std::sync::atomic::AtomicU64 = std::sync::atomic::AtomicU64::new(1);
        NEXT.fetch_add(1, std::sync::atomic::Ordering::Relaxed)
    }

    pub fn insert(&mut self, key: crate::symbol::Symbol, value: CompiledFunction) {
        self.insert_shared(key, Arc::new(value));
    }

    /// Insert a body another table already owns, sharing it instead of
    /// copying it (an imported module's routines are installed in both the
    /// importer's table and the per-import table).
    pub fn insert_shared(&mut self, key: crate::symbol::Symbol, value: Arc<CompiledFunction>) {
        self.insert_lazy(key, Arc::new(crate::compiled_lazy::LazyFn::ready(value)));
    }

    /// Insert a slot, which may still be encoded (ADR-12026 §2.2).
    pub fn insert_lazy(
        &mut self,
        key: crate::symbol::Symbol,
        value: Arc<crate::compiled_lazy::LazyFn>,
    ) {
        self.id = Self::next_id();
        self.map.insert(key, value);
    }

    /// The routine under `key`, decoding it first if it is still encoded.
    #[inline]
    pub fn get(&self, key: &crate::symbol::Symbol) -> Option<&Arc<CompiledFunction>> {
        self.map.get(key).map(|slot| slot.get())
    }

    /// The slot under `key`, without decoding it.
    #[inline]
    pub fn get_lazy(
        &self,
        key: &crate::symbol::Symbol,
    ) -> Option<&Arc<crate::compiled_lazy::LazyFn>> {
        self.map.get(key)
    }

    #[inline]
    pub fn contains_key(&self, key: &crate::symbol::Symbol) -> bool {
        self.map.contains_key(key)
    }

    #[inline]
    pub fn len(&self) -> usize {
        self.map.len()
    }

    #[inline]
    pub fn is_empty(&self) -> bool {
        self.map.is_empty()
    }

    pub fn keys(&self) -> impl Iterator<Item = &crate::symbol::Symbol> {
        self.map.keys()
    }

    /// Every slot, decoding none.
    pub fn iter_lazy(
        &self,
    ) -> impl Iterator<Item = (&crate::symbol::Symbol, &Arc<crate::compiled_lazy::LazyFn>)> {
        self.map.iter()
    }

    /// Every routine, decoding the ones still encoded.
    pub fn iter(&self) -> impl Iterator<Item = (&crate::symbol::Symbol, &Arc<CompiledFunction>)> {
        self.map.iter().map(|(key, slot)| (key, slot.get()))
    }

    /// Every routine, decoding the ones still encoded.
    pub fn values(&self) -> impl Iterator<Item = &Arc<CompiledFunction>> {
        self.map.values().map(|slot| slot.get())
    }

    /// Nested named subs are compiled as part of their enclosing routine and
    /// therefore do not have a source file at compiler construction time. Once
    /// the enclosing routine's definition is known, stamp that file through
    /// the nested table so its unit metadata follows the lexical declaration.
    pub fn stamp_source_file(&mut self, source_file: Option<String>) {
        for slot in self.map.values_mut() {
            let Some(function) = Self::function_mut(slot) else {
                continue;
            };
            if function.source_file.is_none() {
                function.source_file = source_file.clone();
                function.source_file_sym_cache = std::sync::OnceLock::new();
            }
            if let Some(nested) = &mut function.compiled_fns {
                Arc::make_mut(nested).stamp_source_file(source_file.clone());
            }
        }
        self.id = Self::next_id();
    }

    /// [`Self::stamp_source_file`]'s bytecode-side twin (ADR-0106 Slice 0):
    /// give each routine's compiled CHUNK a source file, so `(chunk, ip)`
    /// resolves to a location without consulting the routine around it.
    ///
    /// A routine that names its own file wins over `file` for its own body and
    /// everything nested in it — `file` is only the enclosing unit's answer for
    /// the routines that have none (`CompiledFunction::source_file == None`
    /// means "the main script", which is exactly what the caller passes).
    pub fn stamp_code_source_file(&mut self, file: crate::symbol::Symbol) {
        let mut changed = false;
        for slot in self.map.values_mut() {
            // Read before `make_mut`: an already-stamped body needs no
            // write, and a shared body (an imported module's routine lives in
            // two tables) would otherwise be deep-cloned for nothing.
            if slot.get().code.source_file.is_some() {
                continue;
            }
            let Some(function) = Self::function_mut(slot) else {
                continue;
            };
            let file = function.source_file_sym().unwrap_or(file);
            changed |= Arc::make_mut(&mut function.code).stamp_source_file(file);
            if let Some(nested) = &mut function.compiled_fns {
                Arc::make_mut(nested).stamp_code_source_file(file);
            }
        }
        // The map's version token gates inline caches, so renew it only when a
        // body actually changed.
        if changed {
            self.id = Self::next_id();
        }
    }

    /// The body of `slot`, copied out of every sharer first.
    fn function_mut(slot: &mut Arc<crate::compiled_lazy::LazyFn>) -> Option<&mut CompiledFunction> {
        if Arc::get_mut(slot).is_none() {
            *slot = Arc::new(crate::compiled_lazy::LazyFn::ready(slot.get().clone()));
        }
        Some(Arc::make_mut(Arc::get_mut(slot)?.body_mut()?))
    }

    /// Mutable access to one body, copying it out of a shared `Arc` first.
    /// Re-draws the version token like every other mutating entry point.
    pub fn make_mut(&mut self, key: &crate::symbol::Symbol) -> Option<&mut CompiledFunction> {
        self.id = Self::next_id();
        self.map.get_mut(key).and_then(Self::function_mut)
    }

    pub fn retain(&mut self, mut f: impl FnMut(&crate::symbol::Symbol, &CompiledFunction) -> bool) {
        self.id = Self::next_id();
        self.map.retain(|key, slot| f(key, slot.get()));
    }

    pub fn into_values(self) -> impl Iterator<Item = Arc<CompiledFunction>> {
        self.map.into_values().map(|slot| slot.get().clone())
    }
}

impl Clone for CompiledFns {
    fn clone(&self) -> Self {
        // A clone is a different allocation, so it must not inherit the
        // original's token (an inline-cache slot pointing into the original
        // would otherwise validate against the copy).
        Self {
            map: self.map.clone(),
            id: if self.map.is_empty() {
                0
            } else {
                Self::next_id()
            },
        }
    }
}

impl FromIterator<(crate::symbol::Symbol, CompiledFunction)> for CompiledFns {
    fn from_iter<T: IntoIterator<Item = (crate::symbol::Symbol, CompiledFunction)>>(
        iter: T,
    ) -> Self {
        let map: CompiledFnMap = iter
            .into_iter()
            .map(|(key, value)| {
                (
                    key,
                    Arc::new(crate::compiled_lazy::LazyFn::ready(Arc::new(value))),
                )
            })
            .collect();
        let id = if map.is_empty() { 0 } else { Self::next_id() };
        Self { map, id }
    }
}

impl Extend<(crate::symbol::Symbol, CompiledFunction)> for CompiledFns {
    fn extend<T: IntoIterator<Item = (crate::symbol::Symbol, CompiledFunction)>>(
        &mut self,
        iter: T,
    ) {
        self.id = Self::next_id();
        self.map.extend(iter.into_iter().map(|(key, value)| {
            (
                key,
                Arc::new(crate::compiled_lazy::LazyFn::ready(Arc::new(value))),
            )
        }));
    }
}

impl IntoIterator for CompiledFns {
    type Item = (crate::symbol::Symbol, Arc<CompiledFunction>);
    type IntoIter = std::vec::IntoIter<Self::Item>;
    fn into_iter(self) -> Self::IntoIter {
        self.map
            .into_iter()
            .map(|(key, slot)| (key, slot.get().clone()))
            .collect::<Vec<_>>()
            .into_iter()
    }
}

impl<'a> IntoIterator for &'a CompiledFns {
    type Item = (&'a crate::symbol::Symbol, &'a Arc<CompiledFunction>);
    type IntoIter = Box<dyn Iterator<Item = Self::Item> + 'a>;
    fn into_iter(self) -> Self::IntoIter {
        Box::new(self.iter())
    }
}

/// Payload of [`OpCode::MarkRwArgRefContextCallee`] — ADR-0067's argument
/// producer for a nameless callee. Boxed so the variant costs one pointer and
/// the `opcode_size_guard` budget is untouched.
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct RwArgCalleeMark {
    /// Which positional parameter of the callee's *signature* this argument
    /// binds to — named arguments earlier in the list do not consume one.
    /// [`RWARG_POSITIONAL_UNKNOWN`] when an earlier `|slip` makes the index
    /// unknowable at compile time (only [`RwArgCallee::Named`] emits it).
    pub positional: u32,
    /// How many argument values sit above the callee on the stack when this op
    /// runs (its index in the syntactic argument list, named arguments
    /// included, since each leaves exactly one value): the callee is at
    /// `stack.len() - stack_offset - 2`.
    pub stack_offset: u32,
    /// How to reach the callee from there.
    pub callee: RwArgCallee,
}

/// Payload of [`OpCode::SlipArgCells`]. Boxed so the variant costs one pointer
/// and the `opcode_size_guard` budget is untouched.
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct SlipArgMark {
    /// Which callee. The positional is [`RWARG_POSITIONAL_UNKNOWN`]: the
    /// elements spread over several parameters.
    pub mark: RwArgCalleeMark,
    /// How many values sit above the slip's operand.
    pub depth: u32,
}

/// Payload of [`OpCode::IndexArgRef`]. Boxed so the variant costs one pointer
/// and the `opcode_size_guard` budget is untouched.
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct IndexArgRefMark {
    /// Which callee, and which of its positional parameters this argument binds
    /// to.
    pub mark: RwArgCalleeMark,
    /// Mirrors [`OpCode::Index`]: true for `[...]`, false for `{...}`/`<...>`.
    pub is_positional: bool,
}

impl OpCode {
    /// The callee of an op that asks a callee's signature about one argument.
    // Cost: O(1).
    pub fn rw_arg_callee_mut(&mut self) -> Option<&mut RwArgCallee> {
        match self {
            OpCode::MarkRwArgRefContextCallee(mark) | OpCode::RwArgCalleeBindsContainer(mark) => {
                Some(&mut mark.callee)
            }
            OpCode::SlipArgCells(slip) => Some(&mut slip.mark.callee),
            OpCode::IndexArgRef(index) => Some(&mut index.mark.callee),
            _ => None,
        }
    }
}

/// Where [`RwArgCalleeMark`]'s callee comes from.
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum RwArgCallee {
    /// `<invocant>.NAME(...)` — the invocant is the stack value, `NAME` is a
    /// compile-time constant (this covers the quoted spelling `$s."take"()`
    /// too, which compiles to a constant name).
    Method { name_idx: u32 },
    /// `$code(...)` / `$code.(...)` — the stack value *is* the code object.
    Code,
    /// `&g(...)` — nothing is pushed; the callee is the code variable this
    /// constant names, resolved exactly as `CallOnCodeVar` resolves it:
    /// `upvalue` and `local_slot` are that op's.
    CodeVar {
        name_idx: u32,
        upvalue: Option<u32>,
        local_slot: Option<u32>,
    },
    /// `g(...)` — a named routine call (`CallFunc` / `CallFuncNamed`, or a
    /// user-defined operator's `CallFunc`-shaped dispatch); nothing is pushed
    /// for the callee. Answered over every registered candidate of the name,
    /// then, when none is registered, over the lexical `&g` a `my &g = sub
    /// ...` binds.
    Named { name_idx: u32 },
}

/// [`RwArgCalleeMark::positional`] for an argument after a `|slip`: its
/// signature index is only known at run time, so the gate asks whether *any*
/// positional parameter binds the caller's container.
pub const RWARG_POSITIONAL_UNKNOWN: u32 = u32::MAX;

/// [`OpCode::MarkRwArgRefContext`]'s `positional` for a *named* argument
/// (`f(:$!a)`, `f(a => $c.v)`): the gate asks whether any named parameter
/// binds the caller's container (#20421). Over-approximating across the
/// names, as across a `multi`'s candidates.
pub const RWARG_NAMED: u32 = u32::MAX - 1;

/// Added to a [`RwArgCalleeMark::positional`] that is a signature index: the
/// gate asks about a slice argument (`f(@a[1..*])`), whose element containers
/// a parameter also takes when the body writes its elements
/// (`ParamDef::takes_element_containers`).
pub const RWARG_SLICE: u32 = 1 << 30;

/// The source descriptor of a named argument that holds no container: one the
/// compiler judged so in a call with other named arguments, or a variable the
/// call site found bound to a value. No variable name starts with it.
pub const BARE_NAMED_SOURCE: &str = "!";

/// Out-of-band named-argument spec for a `CallFuncNamed` site: which of the
/// call's stack values are named-arg values, and under which keys.
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct NamedArgsSpec {
    /// In argument (stack) order.
    pub entries: Vec<NamedArgEntry>,
    /// The entries' keys, in the same order, for a lane that binds the
    /// values by key straight off the stack (`try_ctor_lane_kv_at_site`).
    pub keys: Vec<Symbol>,
}

impl NamedArgsSpec {
    /// The spec of a call with no named arguments: what the construction
    /// lane reads for a bare `Class.new` (#22816).
    pub const EMPTY: NamedArgsSpec = NamedArgsSpec {
        entries: Vec::new(),
        keys: Vec::new(),
    };

    /// The spec of `entries` (in stack order).
    pub fn new(entries: Vec<NamedArgEntry>) -> Self {
        let keys = entries.iter().map(|e| e.sym).collect();
        NamedArgsSpec { entries, keys }
    }
}

/// One named argument of a [`NamedArgsSpec`].
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct NamedArgEntry {
    /// Position among the call's `arity` stack values.
    pub pos: u32,
    /// The interned key, for the light path's `Symbol` compare.
    pub sym: Symbol,
    /// The key string, for fallback Pair materialization.
    pub key: String,
    /// The constant-pool index of the key as a `Str` value: a Pair built
    /// from it shares the constant's body instead of copying the string.
    pub key_idx: u32,
    /// `Some((name_idx, slot))` when the value is a plain variable read whose
    /// `WrapVarRef { name_idx, slot }` the site applies only where a Pair is
    /// built (`materialize_named_args`): a lane that binds the value by key
    /// takes it bare, without the `VarRef` allocation.
    pub wrap: Option<(u32, u32)>,
    /// The value is a readonly parameter's (`-> $i { C.new(k => $i) }`):
    /// the Pair-building route wraps it in the readonly binding container a
    /// `MakeNamedArg { readonly: true }` would have built.
    pub readonly: bool,
}

/// Precomputed bind plan for the light named-call path: what
/// `call_compiled_function_light`'s binding loop needs per call, derived once
/// per `CompiledFunction` instead of re-deriving match keys / locals slots /
/// env-mirror gates from strings on every call. Built whenever the signature
/// has at least one named parameter (all-named or mixed positional+named).
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct NamedCallPlan {
    /// One entry per parameter, in `param_defs` order.
    pub params: Vec<LightParamBind>,
    /// Whether the body reads `@_` (has a `@_` local), so the caller's
    /// positional args must be materialized into it.
    pub uses_arg_array: bool,
    /// Number of positional (non-named) parameters, for arity errors.
    pub positional_count: usize,
    /// Whether `params` has a [`LightParamBind::NamedSlurpy`].
    pub named_slurpy: bool,
    /// Whether `params` has a [`LightParamBind::ArraySlurpy`].
    pub array_slurpy: bool,
}

impl NamedCallPlan {
    /// Whether a parameter other than a `*%o` takes the named argument `key`.
    // Cost: O(p), p = parameters and their aliases.
    pub fn takes_named(&self, key: &str) -> bool {
        self.params.iter().any(|pb| match pb {
            LightParamBind::Named(n) => {
                n.match_key == key
                    || n.alias_keys.iter().any(|k| k == key)
                    || n.outer_alias_keys.iter().any(|k| k == key)
            }
            LightParamBind::Positional(_)
            | LightParamBind::ArraySlurpy { .. }
            | LightParamBind::NamedSlurpy { .. } => false,
        })
    }
}

/// One parameter's bind entry in a [`NamedCallPlan`].
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum LightParamBind {
    Positional(PositionalParamBind),
    Named(NamedParamBind),
    /// A plain `*@r` ([`FastParamCheck::is_plain_slurpy`]): it takes the
    /// positional arguments the parameters before it left.
    ArraySlurpy {
        /// The parameter's locals slot, when it has one.
        slot: Option<usize>,
        /// Whether the bound Array must also be written into the overlay env.
        needs_env: bool,
    },
    /// A plain `*%o` ([`FastParamCheck::is_plain_slurpy`]): it takes the named
    /// arguments no other parameter does.
    NamedSlurpy {
        /// The parameter's locals slot, when it has one.
        slot: Option<usize>,
        /// Whether the bound Hash must also be written into the overlay env.
        needs_env: bool,
    },
}

/// Per-positional-parameter entry of a [`NamedCallPlan`] (mixed signatures).
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct PositionalParamBind {
    /// The parameter's locals slot (by `pd.name`), when it has one.
    pub slot: Option<usize>,
    /// Whether the bound value must also be written into the overlay env.
    pub needs_env: bool,
    /// Whether the parameter is required (missing => arity error).
    pub required: bool,
}

/// Per-parameter entry of a [`NamedCallPlan`].
#[derive(Clone, Debug, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct NamedParamBind {
    /// The key a caller's `:key(value)` pair must carry (sigil/twigil stripped).
    pub match_key: String,
    /// `match_key` interned, for the spec-based (out-of-band) named lookup.
    pub match_key_sym: Symbol,
    /// The parameter's locals slot (by `pd.name`), when it has one.
    pub slot: Option<usize>,
    /// Whether the bound value must also be written into the overlay env
    /// (a name-based reader exists for the slot / the param has no slot).
    pub needs_env: bool,
    /// Whether the parameter is required (missing => X::AdHoc).
    pub required: bool,
    /// `sub_signature` alias keys that also match this param
    /// (e.g. `colour` for `:color(:$colour)`).
    pub alias_keys: Vec<String>,
    /// On a match, every `sub_signature` name is additionally bound to the
    /// value: (bind name, its locals slot, the bind name interned, whether a
    /// supplied value must also be mirrored into the overlay env -- the same
    /// `needs_env_sync` rule a plain parameter's slot follows).
    pub alias_binds: Vec<(String, Option<usize>, Symbol, bool)>,
    /// The parameter is a rename (`:color(:$colour)`, `:color($c)`): only the
    /// `alias_binds` leaves are body variables, so the wrapper's own name
    /// (`color`) is neither bound nor marked readonly -- the leaves are.
    pub rename: bool,
    /// `outer_sub_signature` alias keys (sigils trimmed) that also match.
    pub outer_alias_keys: Vec<String>,
    /// The parameter declares a fast type (`Bool :$flag`): a supplied value is
    /// checked by name before it binds.
    pub typed: bool,
    /// The constant default (`:$flag = True`, already verified against the
    /// type) an unsupplied call binds. `None` for no default.
    pub fill: Option<Value>,
    /// The slot of an earlier positional parameter whose value is this
    /// parameter's default (`Int :$target = $n`): an unsupplied call binds
    /// that value as if it had been passed, type check included (#19680).
    pub fill_from_slot: Option<usize>,
    /// An unsupplied call binds the parameter's type object (a rename: its
    /// leaf's) and evaluates the default inside the callee frame, right
    /// before the body (`vm_call_light_named_prologue`), as the method fast
    /// binder's default prologue does (ADR-15737 D1). Set only where `fill`
    /// is not and the default may run after every parameter is bound
    /// ([`crate::opcode::default_prologue_scan::light_named_default_deferrable`]).
    pub deferred: bool,
    /// The type is a coercion (`Real() :$value`): the light path serves only
    /// a call whose value for it is already of the target type
    /// ([`crate::opcode::inline_param_admission`]).
    pub coerces: bool,
}

/// A compiled function body (SubDecl compiled to bytecode).
pub type MemoCache = std::sync::Arc<std::sync::Mutex<Vec<(Vec<Value>, Value)>>>;

/// The type constraints the light call paths are allowed to check inline, as a
/// discriminant rather than the constraint's spelling.
///
/// Only these eight names get a routine onto the light/positional-light call
/// paths at all (`Interpreter::is_fast_type_name`, the sole gate in
/// `vm_call_eligibility.rs`), so classifying the constraint string once at
/// registration time turns the per-call check from a `match` over `&str`
/// (length dispatch plus a byte compare against five three-letter candidates)
/// into a jump table over a `u8`. `Wild` covers `Any`/`Mu`/`Cool`, which accept
/// every value including a bare type object.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum FastParamType {
    Int,
    Str,
    Num,
    Bool,
    Rat,
    /// The lowercase native scalar spellings `int`/`str`/`num` (#8686 Phase
    /// 0). Kept as distinct tags from `Int`/`Str`/`Num` rather than merged
    /// into them, because a bare type-object argument must be REJECTED for a
    /// native slot but accepted for a boxed one (`sub f(int $x){}; f(int)`
    /// dies "Cannot unbox a type object (int) to int" in both raku and
    /// mutsu, unlike `sub f(Int $x){}; f(Int)`, which legitimately returns
    /// the `Int` type object) -- see
    /// `t/vm/frames/light-call-bare-type-accepts-type-object.t` for the
    /// boxed case this must not disturb. `NativeInt` additionally accepts a
    /// `Bool` argument (`Bool` "does" `Int`, `t/nativecall/bool-native-int-unbox.t`),
    /// which the boxed `Int` tag deliberately does not. Only the plain
    /// full-width `int`; the sized and C-width-alias spellings are
    /// [`Self::NativeIntSized`].
    NativeInt,
    /// Every other native integer spelling (`int8`..`int64`, `uint`,
    /// `uint8`..`uint64`, `byte`, and the C-width aliases `long`, `size_t`,
    /// ...; see `native_types::is_native_int_type`). Admits exactly what
    /// [`Self::NativeInt`] admits; the light bind sites then apply the same
    /// `wrap_native_int_for_binding` the general binder applies, under the
    /// parameter's own spelling (#9506). The spelling itself is carried by
    /// `FastParamCheck::Fast::name_sym`.
    NativeIntSized,
    NativeStr,
    NativeNum,
    /// `Any` / `Mu`: satisfied by every value.
    ///
    /// `Cool` is deliberately NOT here. It is a real type: a user class
    /// instance does not do `Cool`, so treating it as a wildcard made
    /// `sub f(Cool $c)` accept anything (`t/light-call-type-check-tags.t`
    /// pins the rejection). A `Cool` constraint is therefore not a fast type
    /// at all -- it leaves the light paths and is enforced by the general
    /// binder, which consults the class MRO (#7573).
    Wild,
    /// Core's `subset UInt of Int where { not .DEFINITE or $_ >= 0 }`. The
    /// light paths answer a plain `Int`/`BigInt`/`Bool` value inline (a sign
    /// test) and hand every other shape -- a type object, an allomorph, an
    /// enum, an `Int` subclass -- to the full type matcher, so the answer is
    /// always the general binder's (`Interpreter::light_uint_check`). FiniteField's
    /// `multi infix:<*>(UInt $a, UInt $b --> UInt)` is the shape this admits
    /// (#10110).
    UInt,
    /// Core's `Numeric` role. A built-in number (`Int`, `Num`, `Rat`,
    /// `FatRat`, `Complex`, `Bool`) is answered inline; every other shape --
    /// a type object, an allomorph, an enum, a class that does `Numeric` -- is
    /// handed to the full type matcher, as for [`Self::UInt`]
    /// (`Interpreter::light_assisted_check`). Math modules type nearly every
    /// parameter `Numeric:D` (Math::Splines' `div-z`), which kept each such
    /// call off the light paths.
    Numeric,
    /// Core's `Real` role: as [`Self::Numeric`], except that a `Complex` is
    /// not one.
    Real,
}

impl FastParamType {
    /// Whether a value of this kind can need the interpreter's type matcher:
    /// a subset (`UInt`) or a role (`Numeric`, `Real`) that a value outside
    /// the built-in number shapes can still satisfy. Such a kind is checked
    /// by `Interpreter::light_assisted_check` at every bind site that has the
    /// interpreter, and refused by the pure tagged check otherwise.
    // Cost: O(1).
    #[inline]
    pub fn interp_assisted(self) -> bool {
        matches!(self, Self::UInt | Self::Numeric | Self::Real)
    }
}

impl FastParamType {
    /// Classify a type-constraint spelling, or `None` when it is not one the
    /// light paths handle. This is the single source of truth behind
    /// `Interpreter::is_fast_type_name`.
    pub fn of(name: &str) -> Option<Self> {
        Some(match name {
            "Int" => Self::Int,
            "Str" => Self::Str,
            "Num" => Self::Num,
            "Bool" => Self::Bool,
            "Rat" => Self::Rat,
            "int" => Self::NativeInt,
            "str" => Self::NativeStr,
            "num" => Self::NativeNum,
            "Any" | "Mu" => Self::Wild,
            "UInt" => Self::UInt,
            "Numeric" => Self::Numeric,
            "Real" => Self::Real,
            n if crate::native_types::is_native_int_type(n) => Self::NativeIntSized,
            _ => return None,
        })
    }
}

/// A parameter's precomputed type-check plan (see [`FastParamType`]), parallel
/// to `CompiledFunction::param_defs`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum FastParamCheck {
    /// The parameter has no type constraint: nothing to check.
    Unconstrained,
    /// An untyped `&c` parameter: no declared constraint, but the sigil
    /// itself requires a `Callable` argument (rakudo: `sub g(&c) {}; g(1)`
    /// dies with "expected Callable but got Int", #10640).
    ImplicitCallable,
    /// A parameter whose nominal type is `Any`: an explicit `Any $x`, or an
    /// untyped routine `$x` / `\x` (implicitly `Any`). Every value the light
    /// paths see is `Any` except a `Mu`-only one — the `Mu` type object, or a
    /// class that `is Mu` — which rakudo rejects ("expected Any but got Mu",
    /// #10878). A block's untyped parameter is implicitly `Mu` and stays
    /// [`Self::Unconstrained`].
    RequiresAny,
    /// Check `kind`; `name_sym` is the constraint name pre-interned, so the
    /// bare-type-object case (`sub f(Int $a); f(Int)`) compares two `Symbol`s
    /// instead of resolving one to a `&str` and comparing bytes.
    ///
    /// `smiley` is a parameter's `:D`/`:U` (`Str:D $s`), split off so `kind`
    /// and `name_sym` name the nominal base; only a parameter of a concrete
    /// boxed kind carries one ([`TypeSmiley::param_kind_admits`]). A return
    /// type keeps its smiley apart (`CompiledFunction::return_smiley`).
    Fast {
        kind: FastParamType,
        name_sym: Symbol,
        smiley: Option<TypeSmiley>,
    },
    /// A positional `$` parameter typed with a plain name that is no core
    /// type (`sub f(Trie $t)`), or with that name and `:D` (`Trie:D $t`): the
    /// name pre-interned, without the smiley. Its meaning is the
    /// scope's, so no shape test answers it: the positional-light gate
    /// admits the call only when the routine's parameter type cache
    /// (ADR-22584), which holds the full spelling, resolves it and the
    /// instance memo accepts this call's argument; the light binders then
    /// have nothing left to check.
    Nominal { name_sym: Symbol },
}

/// The definiteness smiley a light-checkable return type carries
/// (`--> Bool:D`, `--> Int:U`), split off its nominal base so the base can
/// still be classified as a [`FastParamType`].
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum TypeSmiley {
    /// `:D`: the value must be an object instance, not a type object.
    Definite,
    /// `:U`: the value must be a type object.
    Undefined,
}

impl TypeSmiley {
    /// Whether a parameter of `kind` may carry a smiley on the light paths:
    /// the boxed concrete kinds, whose every admitted value is either a type
    /// object (`:U`) or a defined object (`:D`) by its shape alone, and the
    /// interpreter-assisted `UInt`/`Numeric`/`Real`, whose admitted values are
    /// built-in numbers, type objects and objects, each as plainly one or the
    /// other. `Any`/`Mu` (any value at all) and the native kinds (no type
    /// objects) keep the general binder.
    // Cost: O(1).
    pub fn param_kind_admits(kind: FastParamType) -> bool {
        matches!(
            kind,
            FastParamType::Int
                | FastParamType::Str
                | FastParamType::Num
                | FastParamType::Bool
                | FastParamType::Rat
                | FastParamType::Numeric
                | FastParamType::Real
                | FastParamType::UInt
        )
    }

    /// Split a trailing `:D` / `:U` off a type spelling. `:_` (and no smiley)
    /// leave the spelling as it is and report `None`.
    // Cost: O(1).
    pub fn split(spec: &str) -> (&str, Option<Self>) {
        if let Some(base) = spec.strip_suffix(":D") {
            (base, Some(Self::Definite))
        } else if let Some(base) = spec.strip_suffix(":U") {
            (base, Some(Self::Undefined))
        } else {
            (spec, None)
        }
    }
}

impl FastParamCheck {
    /// The plan for parameter `pd`: [`Self::of`] its type constraint, except
    /// that an untyped `&` parameter still checks the implicit `Callable`.
    pub fn of_param(pd: &ParamDef) -> Option<Self> {
        if pd.type_constraint.is_none() && pd.name.starts_with('&') && !pd.slurpy {
            return Some(Self::ImplicitCallable);
        }
        if Self::implicitly_any(pd) || pd.type_constraint.as_deref() == Some("Any") {
            return Some(Self::RequiresAny);
        }
        if let Some(tc) = pd.type_constraint.as_deref()
            && let (base, Some(smiley)) = TypeSmiley::split(tc)
        {
            return FastParamType::of(base)
                .filter(|&kind| TypeSmiley::param_kind_admits(kind))
                .map(|kind| Self::Fast {
                    kind,
                    name_sym: Symbol::intern(base),
                    smiley: Some(smiley),
                });
        }
        Self::of(pd.type_constraint.as_ref())
    }

    /// The sigil (`@` or `%`) of a plain positional aggregate parameter the
    /// positional-light paths may bind, or `None` for every other parameter.
    ///
    /// Plain means: untyped, no trait, no default, `where`, shape or
    /// sub-signature, and a bare identifier after the sigil (no twigil, not
    /// the implicit `@_`/`%_`). Such a parameter binds the caller's container
    /// itself: mutsu's `Array`/`Hash` are shared by reference and assignment
    /// to one stores in place, so element writes, `.push` and a whole `=`
    /// all reach the caller with no writeback. Whether a given *argument* may
    /// take that bind is decided per call
    /// (`Interpreter::positional_light_aggregate_args_admitted`).
    pub fn light_aggregate_sigil(pd: &ParamDef) -> Option<char> {
        Self::plain_aggregate_sigil(pd).filter(|_| pd.no_traits())
    }

    /// Is `pd` a positional `@x is copy`, plain in every other respect (as
    /// [`Self::light_aggregate_sigil`])? It binds an Array of its own.
    // Cost: O(1).
    pub fn is_copied_array(pd: &ParamDef) -> bool {
        matches!(pd.traits.as_slice(), [t] if t == "copy")
            && pd.trait_args.is_empty()
            && Self::plain_aggregate_sigil(pd) == Some('@')
    }

    /// The sigil of a positional aggregate parameter that is plain but for
    /// its traits.
    // Cost: O(1).
    fn plain_aggregate_sigil(pd: &ParamDef) -> Option<char> {
        let mut chars = pd.name.chars();
        let sigil = chars.next().filter(|c| matches!(c, '@' | '%'))?;
        let plain = chars.next().is_some_and(|c| c.is_alphabetic())
            && !pd.named
            && !pd.slurpy
            && !pd.double_slurpy
            && !pd.onearg
            && !pd.sigilless
            && !pd.is_invocant
            && !pd.optional_marker
            && pd.default.is_none()
            && pd.type_constraint.is_none()
            && pd.type_capture.is_none()
            && pd.where_constraint.is_none()
            && pd.literal_value.is_none()
            && pd.sub_signature.is_none()
            && pd.outer_sub_signature.is_none()
            && pd.code_signature.is_none()
            && pd.shape_constraints.is_none();
        plain.then_some(sigil)
    }

    /// How many slurpies end the signature `defs` in a shape the
    /// positional-light bind fills itself: a plain `*@r`, a plain `*%o`, or
    /// both in that order, or a plain `|c`, after required positionals only. `None` when the
    /// signature has a slurpy of any other kind or place.
    ///
    /// Plain means what it does for [`Self::light_aggregate_sigil`].
    // Cost: O(p), p = parameters.
    pub fn light_trailing_slurpies(defs: &[ParamDef]) -> Option<usize> {
        let first = defs.iter().position(|pd| pd.slurpy)?;
        let (fixed, tail) = defs.split_at(first);
        if fixed
            .iter()
            .any(|pd| pd.named || pd.optional_marker || pd.default.is_some())
        {
            return None;
        }
        let plain = Self::is_plain_slurpy;
        match tail {
            [one] if plain(one, '@') || plain(one, '%') || Self::is_plain_capture(one) => Some(1),
            [list, hash] if plain(list, '@') && plain(hash, '%') => Some(2),
            _ => None,
        }
    }

    /// Whether `pd` is a named `|c` with nothing attached: no type, trait,
    /// `where` or sub-signature.
    // Cost: O(1).
    pub fn is_plain_capture(pd: &ParamDef) -> bool {
        pd.is_plain_capture()
            && pd.no_traits()
            && pd.name.starts_with(|c: char| c.is_alphabetic())
            && !pd.optional_marker
            && pd.default.is_none()
            && pd.type_constraint.is_none()
            && pd.type_capture.is_none()
            && pd.where_constraint.is_none()
            && pd.literal_value.is_none()
            && pd.outer_sub_signature.is_none()
            && pd.code_signature.is_none()
    }

    /// Whether `pd` is a slurpy `*@x` / `*%x` (its `sigil`) that is plain as
    /// [`Self::light_aggregate_sigil`] means it.
    // Cost: O(1), plus a copy of a slurpy parameter's definition.
    pub fn is_plain_slurpy(pd: &ParamDef, sigil: char) -> bool {
        pd.slurpy && {
            let mut bare = pd.clone();
            bare.slurpy = false;
            Self::light_aggregate_sigil(&bare) == Some(sigil)
        }
    }

    /// Is `pd` an untyped parameter whose implicit nominal type is `Any`? The
    /// general binder's rule (`bind_function_args_values`): a routine's `$x` /
    /// `\x` / `:$x`, but not a block's (implicitly `Mu`), and not one whose
    /// `where` clause takes over the check or whose sigil has its own.
    pub fn implicitly_any(pd: &ParamDef) -> bool {
        pd.type_constraint.is_none()
            && pd.where_constraint.is_none()
            && !pd.block_param
            && !pd.slurpy
            && !pd.name.starts_with(['@', '%', '&'])
    }

    /// [`Self::Nominal`] for `pd`, or `None` unless it is a plain positional
    /// `$` parameter (no twigil, trait, default, `where`, capture or
    /// sub-signature) typed with a name that is not a core type, with or
    /// without `:D`, or with a core type [`inline_param_admission`] answers for. A `:U` / `:_` keeps the general binder (ADR-22584 §2.2):
    /// the instance memo answers only for instances, which are all definite.
    // Cost: O(|name|).
    pub fn nominal_of_param(pd: &ParamDef) -> Option<Self> {
        let spelling = pd.type_constraint.as_deref()?;
        let tc = spelling.strip_suffix(":D").unwrap_or(spelling);
        // A `$` parameter's name is stored without its sigil (`$x` is `x`);
        // `@`/`%`/`&` and twigils keep a leading punctuation byte.
        let plain_param = pd
            .name
            .as_bytes()
            .first()
            .is_some_and(|b| b.is_ascii_alphabetic() || *b == b'_')
            && pd.name != "_"
            && pd.name != "self"
            && !pd.named
            && !pd.slurpy
            && !pd.double_slurpy
            && !pd.onearg
            && !pd.sigilless
            && !pd.is_invocant
            && !pd.optional_marker
            && !pd.is_type_only()
            && pd.default.is_none()
            && pd.type_capture.is_none()
            && pd.where_constraint.is_none()
            && pd.no_traits()
            && pd.literal_value.is_none()
            && pd.sub_signature.is_none()
            && pd.outer_sub_signature.is_none()
            && pd.code_signature.is_none()
            && pd.shape_constraints.is_none();
        let plain_name = !tc.starts_with("CORE::")
            && tc.split("::").all(|seg| {
                seg.starts_with(|c: char| c.is_ascii_alphabetic() || c == '_')
                    && seg
                        .chars()
                        .all(|c| c.is_ascii_alphanumeric() || c == '_' || c == '-')
            })
            && !crate::known_types::is_known_type_constraint(tc)
            && !crate::native_types::is_native_int_type(tc);
        // A core type the argument's shape answers for is admitted per call
        // like a user type (`light_nominal_args_admitted`).
        let admitted_name =
            plain_name || inline_param_admission::InlineParamAdmission::of(spelling).is_some();
        (plain_param && admitted_name).then(|| Self::Nominal {
            name_sym: Symbol::intern(tc),
        })
    }

    /// The plan for a `type_constraint` field, or `None` when the constraint is
    /// not one the light paths handle (such a routine never reaches them).
    pub fn of(constraint: Option<&String>) -> Option<Self> {
        match constraint {
            None => Some(Self::Unconstrained),
            Some(tc) => FastParamType::of(tc).map(|kind| Self::Fast {
                kind,
                name_sym: Symbol::intern(tc),
                smiley: None,
            }),
        }
    }
}

/// A routine's resolved return type, cached for one registry write
/// generation and one declaring package (ADR-21102 §2.2): the spelling it was
/// resolved from, what `resolve_return_spec_in` made of it, and the type half
/// of the instance type-check memo's key for it (§2.3), `None` when the memo
/// refuses the spec.
#[derive(Debug, Clone)]
pub struct ReturnSpecEntry {
    pub generation: u64,
    pub def_package: Symbol,
    pub spec: Arc<str>,
    pub resolved: Arc<str>,
    pub memo_type: Option<(Symbol, bool)>,
    /// Whether `resolved` names a definite return value (`--> 42`,
    /// `is_definite_return_spec`) rather than a type.
    pub definite: bool,
}

/// The one-entry cache of [`ReturnSpecEntry`] a routine keeps. It follows the
/// method-site memo's synchronization (`MethodSiteCaches`): one lock per
/// entry, tagged with the interpreter's registry write generation, which
/// starts in a range of its own per interpreter. A cloned routine starts cold.
#[derive(Debug, Default)]
pub struct ReturnSpecCache(std::sync::Mutex<Option<ReturnSpecEntry>>);

impl Clone for ReturnSpecCache {
    fn clone(&self) -> Self {
        Self::default()
    }
}

impl ReturnSpecCache {
    /// The entry for `spec` declared in `def_package`, when it was filled in
    /// `generation`.
    // Cost: O(|spec|) for the spelling compare, one uncontended lock.
    pub fn get(&self, generation: u64, def_package: Symbol, spec: &str) -> Option<ReturnSpecEntry> {
        let guard = self.0.lock().unwrap_or_else(|e| e.into_inner());
        guard
            .as_ref()
            .filter(|e| {
                e.generation == generation && e.def_package == def_package && &*e.spec == spec
            })
            .cloned()
    }

    /// The entry filled in `generation` whose spec resolved to `resolved`:
    /// what a method's return check asks once the call has handed it the
    /// resolved spelling alone.
    // Cost: O(|resolved|) for the spelling compare, one uncontended lock.
    pub fn get_resolved(&self, generation: u64, resolved: &str) -> Option<ReturnSpecEntry> {
        let guard = self.0.lock().unwrap_or_else(|e| e.into_inner());
        guard
            .as_ref()
            .filter(|e| e.generation == generation && &*e.resolved == resolved)
            .cloned()
    }

    // Cost: one uncontended lock.
    pub fn set(&self, entry: ReturnSpecEntry) {
        *self.0.lock().unwrap_or_else(|e| e.into_inner()) = Some(entry);
    }
}

#[derive(Debug, Clone)]
pub struct CompiledFunction {
    pub code: Arc<CompiledCode>,
    /// What a call of this routine needs from its frame (ADR-23784 D1), a
    /// function of its compiled shape alone. Read through the VM's
    /// `routine_frame_needs`. Not serialized.
    pub frame_needs_memo: frame_needs::FrameNeedsMemo,
    /// Memoized [`Self::positional_prologue`]. Not serialized.
    pub positional_prologue_memo: positional_prologue::PositionalPrologueMemo,
    /// Source file the routine was declared in (None = main script); flows
    /// from `FunctionDef::source_file` for backtrace frame attribution.
    pub source_file: Option<String>,
    pub params: Arc<Vec<String>>,
    pub param_defs: Arc<Vec<ParamDef>>,
    pub return_type: Option<String>,
    /// Whether the return type can name nothing an activation binds: no type
    /// capture, sigilless or other local, or constant of any scope around the
    /// declaration, and not compiled inside an `EVAL` (ADR-21102 §2.1).
    /// `false` when in doubt; only then is the resolved spec cached.
    pub return_spec_capture_free: bool,
    /// The resolved return type of the last call (ADR-21102 §2.2).
    pub return_spec_cache: ReturnSpecCache,
    pub fingerprint: u64,
    /// Whether this routine's frame is omitted from backtraces.
    pub is_hidden_from_backtrace: bool,
    /// When true, this sub has an explicit empty signature `()` and should reject any arguments.
    pub empty_sig: bool,
    /// When true, this sub is declared `is rw`.
    pub is_rw: bool,
    /// When true, calls memoize successful results by argument values.
    pub is_cached: bool,
    /// When true, this sub is declared `is raw` and Proxy values should NOT be auto-FETCHed.
    pub is_raw: bool,
    /// Whether the declared body spells an explicit `return-rw`. The third
    /// input to [`CompiledFunction::returns_container`] — a routine that
    /// returns through `return-rw` hands its caller a container without
    /// carrying either trait (ADR-0067's `routine_is_rw_capable` reads the
    /// same three facts off a `FunctionDef`). Computed once where the
    /// declaration's body is still in hand; a compiled routine keeps no body
    /// AST to re-derive it from.
    pub uses_return_rw: bool,
    /// A routine compiled under `use v6.c`: its non-`rw` return hands a
    /// `Proxy` back unFETCHed, as rakudo's `nqp::p6decontrv_6c` does (a
    /// `Scalar` is still decontainerized). See
    /// [`CompiledFunction::fetches_returned_proxy`].
    pub keeps_returned_proxy: bool,
    /// True when at least one positional `param_defs` entry carries exactly
    /// the `rw` trait (ADR-0109). Gates the positional-light call path's
    /// per-call alias-capture pre-pass (`capture_var_cell` promotion of a
    /// caller-lexical argument to a shared `ContainerRef`) so a routine with
    /// no `is rw` parameter — the overwhelming majority — pays no per-call
    /// scan for one. Computed once in `precompute_param_name_syms`.
    pub has_rw_positional_param: bool,
    /// True when at least one positional `param_defs` entry is sigilless
    /// (`\x`). Gates the positional-light bind's per-call argument
    /// classification and cell promotion (`vm_call_light_sigilless.rs`), so a
    /// routine with none pays one bool test. Computed once in
    /// `precompute_param_name_syms`.
    pub has_sigilless_positional_param: bool,
    /// True when at least one positional `param_defs` entry carries exactly
    /// the `copy` trait on a plain `$` scalar. The positional-light bind then
    /// leaves that parameter writable, as the general binder does for
    /// `is copy`; a routine with none pays no per-call trait scan.
    /// Computed once in `precompute_param_name_syms`.
    pub has_copy_positional_param: bool,
    /// Bit `i` is set when parameter `i` is a plain `@x`/`%x` the
    /// positional-light paths may bind
    /// ([`FastParamCheck::light_aggregate_sigil`]), so neither the eligibility
    /// test nor the per-call argument shape check
    /// (`positional_light_aggregate_args_admitted`) re-derives it per call
    /// (#12526); zero means a routine pays nothing for the check. A plain
    /// aggregate past index 63 sets no bit and keeps the general binder.
    /// Computed once in `precompute_param_name_syms`.
    pub aggregate_positional_params: u64,
    /// Pre-computed mapping from positional parameter index to locals slot index.
    /// Used by the positional light call fast path to avoid name-based lookup per call.
    pub param_local_slots: Option<Vec<usize>>,
    /// True when the positional parameters *are* the frame: their slots are
    /// `0, 1, ... n-1` and there are no other locals. The light call path then
    /// builds the frame by pushing each bound parameter in order instead of
    /// `Nil`-filling `n` slots and overwriting the first `n` — one write per
    /// slot rather than two, and for a callee like `fib` no fill call at all
    /// (ADR-0077). A per-callee property, so it is settled here rather than
    /// re-derived per call.
    pub params_fill_frame: bool,
    /// True if the function body contains inner sub declarations or closures.
    /// When true, parameters must be written to env (not just locals) so that
    /// nested functions can capture them via closure.
    pub has_inner_subs: bool,
    /// True when `has_inner_subs` is set by closures alone: the body creates
    /// blocks/closures (`closure_compiled_codes`) but declares no routine or
    /// subset (it may also call a code value). The light paths serve such a
    /// body in a frame of its own, whose root a closure it creates captures up
    /// to, with every captured parameter mirrored into it (`needs_env_sync`),
    /// exactly as the full path's scoped overlay (#17497, ADR-20479).
    pub inner_subs_are_closures: bool,
    /// True if the function body *directly* declares a lexical routine via a
    /// top-level `RegisterDecl(Sub)` / `RegisterSubset` opcode (`my sub`, a bare
    /// nested `sub`/`regex`/`token`/`rule`, or a `subset`). Such a routine is
    /// lexically scoped to this body and — unless it escapes by being returned —
    /// must be removed from the (program-global) routine registry when the call
    /// returns. A `my sub` nested inside a `{ }` block within the body is not
    /// counted here: `BlockScope` already restores the registry for it.
    pub declares_inner_routines: bool,
    /// The interpreter's `fatal_mode` at the moment this routine was
    /// registered (mirroring `SubData::captured_fatal_mode` for closures).
    /// `use fatal` is lexically scoped in real Raku: a named sub's own body
    /// must run under the pragma state of ITS OWN declaration site, not
    /// whatever the caller's dynamic `fatal_mode` happens to be at the call
    /// (#9521). Always `false` on a freshly compiled chunk — populated at
    /// registration time by `adapt_compiled_to_def`, which runs while the
    /// declaring statement executes and so sees the correct ambient state.
    pub captured_fatal_mode: bool,
    /// Pre-computed bind plan for the light named-call path
    /// (`call_compiled_function_light`): per-parameter match keys, locals
    /// slots, and env-mirror gates that the binding loop would otherwise
    /// recompute from strings on every call. `Some` exactly when every
    /// parameter is named (the light path's eligibility precondition).
    pub named_call_plan: Option<Box<NamedCallPlan>>,
    /// Deprecation info: (kind, name, package, message).
    /// When set, every call records a deprecation event.
    pub deprecated_info: Option<(String, String, String, String)>,
    /// This routine's typed, resolved IR (ADR-0110), when the compiler could
    /// prove every one of its variables, types and operand kinds. `None` —
    /// the overwhelming majority today — means the routine takes the untyped
    /// path unchanged, which is correct; TRIR never has to prove a negative
    /// about the rest of the program to decline (ADR-0110 §4).
    pub trir: Option<std::sync::Arc<crate::trir_ir::TrChunk>>,
    /// A multi candidate's typed, resolved IR (#22600): compiled with the
    /// same admission as [`Self::trir`], but kept apart from it, so every
    /// path that runs `trir` on a name's routine still leaves a multi to its
    /// dispatch. Only a call whose winner the dispatch already chose, and
    /// whose dispatch frames nothing can read, runs it
    /// (`vm_multi_trir_call`).
    pub multi_trir: Option<std::sync::Arc<crate::trir_ir::TrChunk>>,
    /// Set of variable names declared locally in this function (via `my`).
    /// Used by the positional light call path to distinguish function-local vars
    /// (which should be restored after recursive calls) from captured outer vars
    /// (which should keep their modified values).
    ///
    /// `Symbol`-keyed: the call paths test it against the callee's env-overlay
    /// keys, which are already `Symbol`s, so the return merge compares `u32`s
    /// instead of rebuilding a `HashSet<&str>` (SipHash) on every call.
    pub declared_locals: Option<rustc_hash::FxHashSet<Symbol>>,
    /// Pre-interned `param_defs[i].storage_name()` (the name, or a sigilless
    /// parameter's term key, ADR-12441), parallel to `param_defs`. The call
    /// paths mark every param read-only on entry; without this each mark would
    /// re-hash the parameter name string on every call.
    pub param_name_syms: Vec<Symbol>,
    /// Precomputed type-check plans, parallel to `param_defs` (see
    /// [`FastParamCheck`]). Empty when the precompute has not run (a hand-built
    /// chunk) or when some parameter's constraint is not light-path-checkable;
    /// both cases fall back to the by-name `fast_type_check`.
    pub param_fast_types: Vec<FastParamCheck>,
    /// What binding each parameter does to the incoming value's itemization,
    /// parallel to `param_defs` (see `param_bind_shape::scalar_param_bind`). Empty
    /// when the precompute has not run (a hand-built chunk), which falls back to
    /// re-deriving it from the `ParamDef`.
    pub param_itemize_on_bind: Vec<crate::param_bind_shape::ScalarParamBind>,
    /// The value each *omitted* trailing positional parameter binds, parallel to
    /// `param_defs`. `Some(v)` when the parameter is optional AND its bound-when-
    /// omitted value is a compile-time constant — a literal default (`''`, `1`,
    /// `Nil`) or the type object a bare `?` binds. `None` for a mandatory
    /// parameter, and also for an optional one whose default is an arbitrary
    /// expression ([`Self::positional_prologue`] or the general binder
    /// evaluates it).
    ///
    /// [`Self::light_required_positionals`] is what distinguishes those two
    /// `None` cases; consult it, not this vector, to decide eligibility.
    pub param_const_fills: Vec<Option<Value>>,
    /// How many leading positional parameters a light call MUST be given,
    /// with every parameter past that point fillable from `param_const_fills`
    /// or evaluated in the prologue ([`Self::positional_prologue`]).
    ///
    /// `None` when the signature cannot be served that way — a default the
    /// prologue does not take, or a mandatory parameter sitting after an
    /// optional one. The light paths then
    /// stay off the routine entirely, exactly as they did before defaults were
    /// admitted at all.
    pub light_required_positionals: Option<usize>,
    /// True when the light paths may serve this routine, but **only for a call
    /// that supplies every positional**.
    ///
    /// [`Self::light_required_positionals`] answers `None` for a signature with
    /// an optional parameter the const-fill table cannot represent — a
    /// non-constant default (`$y = $x + 1`), a container literal (`$y = []`),
    /// an arbitrary expression. That verdict is entirely about what the light
    /// bind would have to *produce for an omitted parameter*, yet it forfeited
    /// the routine on **every** call: `f(1, 2)` re-resolved `f` by name and ran
    /// the whole general bind for a default it never evaluated (#7581).
    ///
    /// A call that supplies every positional consults no default, so none of
    /// that verdict applies to it. This flag says so. It is paired at each
    /// dispatch site with an exact arity test against
    /// [`Self::param_local_slots`]; a call short of full arity still falls
    /// through to the general binder, which is the only thing that can evaluate
    /// the default. The flag is set only where the precompute actually ran, so
    /// a hand-built chunk (whose `light_required_positionals` is `None` because
    /// nothing computed it) is not admitted by it.
    pub light_full_arity_only: bool,
    /// The declared return type's precomputed plan (see [`FastParamCheck`]).
    /// `None` when there is no return type, or when it is not one the light
    /// return check handles by tag.
    pub return_fast_type: Option<FastParamCheck>,
    /// The definiteness smiley of the declared return type when
    /// [`Self::return_fast_type`] classified its base (`--> Bool:D` is
    /// `Fast { Bool }` plus `Some(Definite)`); `None` otherwise.
    pub return_smiley: Option<TypeSmiley>,
    /// The constant a *definite* return spec names (`--> Nil`, `--> True`,
    /// `--> False`, `--> 42`), when it is one of those literal constants.
    /// Such a spec is not a type constraint: the body's value is sunk and
    /// discarded and this constant is returned instead (see
    /// `Interpreter::finalize_return_with_spec`). Carrying it precomputed lets
    /// the positional-light path serve the routine with one branch after the
    /// body, instead of declining it to the full call path (#9074). `None`
    /// for no return spec, a type constraint, or a definite spec that is not
    /// a plain constant (`--> $x`, an enum value, an expression), which keep
    /// the general path.
    pub return_definite_const: Option<Value>,
    /// The package this routine was declared in (e.g. `"P"` for a sub in
    /// `package P { ... }`, `"GLOBAL"` for a top-level sub). The dispatch sets
    /// `current_package` from this on entry so package-scoped variable
    /// resolution (`our $x` / a `package { my $x }` lexical read or written from
    /// inside the sub) works on EVERY call — not just the first OTF compile,
    /// which was the only path that previously used the defining package. Call
    /// sites pass the *caller's* package, which is wrong for a by-name call into
    /// another package; this authoritative field fixes all of them at once.
    pub package: String,
    /// Compiled functions this routine's body directly or transitively
    /// declares as nested `sub`s, keyed exactly as they were installed into
    /// the enclosing compile pass's functions table (post name-collision
    /// remap). `None` when the body declares no nested sub.
    ///
    /// A dispatch site that invokes this routine as a detached `Sub` VALUE —
    /// a map/grep block, an operator fallback, a `.wrap` target, `MAIN`, a
    /// reduce/hyper step — is not necessarily still inside the `CompiledFns`
    /// table this routine was originally compiled alongside, so it cannot
    /// resolve a nested `RegisterSub`'s `compiled_routine_keys` from its own
    /// calling context. Without this field such sites substituted
    /// `CompiledFns::default()`, which made a nested sub's declaration plan
    /// fail to resolve its own bytecode and fall back to registering with an
    /// executable AST body — the blocker recorded in
    /// `todo/deep/c6e-legacy-body-drop-blocked-by-gate-rejected-shapes.md`
    /// (ADR-0019 C6e-3c). Every such site should prefer this table over an
    /// empty one before falling back to whatever `CompiledFns` the caller
    /// happens to have in scope.
    pub compiled_fns: Option<std::sync::Arc<CompiledFns>>,
    pub memo_cache: MemoCache,
    /// Lazily-interned [`Self::package`] — see [`Self::package_sym`].
    pub package_sym_cache: std::sync::OnceLock<Symbol>,
    /// Lazily-interned [`Self::source_file`] — see [`Self::source_file_sym`].
    pub source_file_sym_cache: std::sync::OnceLock<Option<Symbol>>,
    /// Memoized [`Self::package_is_routine_scoped`].
    pub package_routine_scoped_cache: std::sync::OnceLock<bool>,
    /// Memoized [`CompiledCode::reads_outer_vars`] of [`Self::code`].
    pub outer_var_reads_cache: std::sync::OnceLock<bool>,
    /// Memoized [`CompiledCode::makes_closure_or_names`] of [`Self::code`]
    /// for this routine's own name.
    pub names_self_or_closes_cache: std::sync::OnceLock<bool>,
}

impl CompiledFunction {
    /// Whether this routine hands its return value back as a **container**
    /// rather than decontainerizing it.
    ///
    /// Raku's rule: an ordinary `sub` decontainerizes what it returns, so a
    /// `Proxy` built in its body reaches the caller already FETCHed; `is raw`,
    /// `is rw` and an explicit `return-rw` each suppress that, so the caller
    /// receives the `Proxy` itself and the FETCH happens at the next *use*.
    /// Only `is raw` used to be tested here, which made `my $x := rw-sub()`
    /// bind the FETCHed value and left the resulting name unassignable
    /// (#7748).
    ///
    /// The same three facts ADR-0067's [`Interpreter::routine_is_rw_capable`]
    /// reads off a `FunctionDef` — this is that oracle asked of a compiled
    /// routine, which carries no body AST and so gets `uses_return_rw`
    /// precomputed at declaration time.
    ///
    /// [`Interpreter::routine_is_rw_capable`]: crate::runtime::Interpreter::routine_is_rw_capable
    pub fn returns_container(&self) -> bool {
        self.is_raw || self.is_rw || self.uses_return_rw
    }

    /// Whether the caller FETCHes a `Proxy` this routine returns: an ordinary
    /// routine does, one that [returns a container](Self::returns_container)
    /// does not, and neither does a 6.c routine
    /// ([`Self::keeps_returned_proxy`], Proxy::Watched, #21684).
    // Cost: O(1).
    pub fn fetches_returned_proxy(&self) -> bool {
        !self.returns_container() && !self.keeps_returned_proxy
    }

    /// Whether the body declares an `is export` routine nested in it that
    /// registration must export at compile time (mutsu#10050). The hoist
    /// pre-pass registers a stripped copy of the same declaration; the
    /// in-sequence plan carries the full traits.
    // Cost: O(p), p = sub declaration plans in the body.
    pub fn has_nested_export_plans(&self) -> bool {
        self.code
            .sub_decl_plans
            .iter()
            .any(|plan| plan.is_export && plan.name_chunk.is_none() && !plan.pass.hoisted)
    }

    /// Stamp a compiled routine and its nested named-subs with their enclosing
    /// routine's source file. Nested bodies are compiled as part of the parent
    /// and otherwise have no independent source metadata.
    pub fn stamp_source_file(&mut self, source_file: Option<String>) {
        if self.source_file.is_none() {
            self.source_file = source_file.clone();
            self.source_file_sym_cache = std::sync::OnceLock::new();
        }
        if let Some(chunk) = &self.trir {
            chunk.note_def_file(self);
        }
        // The bytecode half (ADR-0106 Slice 0): a nested body compiled as part
        // of its parent is built before the parent's file is known, so the
        // ambient stamp `CompiledCode::new()` applies can be `None` here.
        if let Some(file) = self.source_file_sym()
            && self.code.source_file.is_none()
        {
            let _ = Arc::make_mut(&mut self.code).stamp_source_file(file);
        }
        if let Some(nested) = &mut self.compiled_fns {
            Arc::make_mut(nested).stamp_source_file(source_file);
        }
    }

    /// The declaring package as a `Symbol`, interned once per compiled
    /// function. Every call that pushes a `RoutineFrame` needs it, so
    /// interning it per call re-hashed the package string on the hottest
    /// dispatch path (ADR-0037 Slice 1 made all four call paths push a
    /// frame). Mirrors `CompiledCode::const_sym` / `param_name_syms`.
    #[inline]
    pub fn package_sym(&self) -> Symbol {
        *self
            .package_sym_cache
            .get_or_init(|| Symbol::intern(&self.package))
    }

    /// Whether [`Self::package`] is a mangled routine-scope key
    /// (`Pkg::&sub/arity`, used for a nested sub) rather than a real package
    /// name, memoized once per compiled function.
    ///
    /// The underlying `has_routine_scope_marker` is a substring scan for
    /// `"::&"`, and the answer is fixed for the routine — but it was being
    /// re-derived on every call, scanning the whole declaring package name
    /// (`Bench::Light::Path`, `JSON::Fast`) each time. With the per-call
    /// `current_package` writes gone (#8686 Phase 1), this scan was what
    /// remained of `enter_routine_package_outlined`'s cost: 225 Ir per call,
    /// 3.1% of a 20,000-light-call run, for a boolean that cannot change.
    /// Mirrors [`Self::package_sym`].
    pub fn package_is_routine_scoped(&self) -> bool {
        *self
            .package_routine_scoped_cache
            .get_or_init(|| crate::str_scan::has_routine_scope_marker(&self.package))
    }

    /// The declaring source file as a `Symbol` (`None` = main script),
    /// interned once per compiled function — see [`Self::package_sym`] for
    /// why this is cached rather than interned per call.
    #[inline]
    pub fn source_file_sym(&self) -> Option<Symbol> {
        *self.source_file_sym_cache.get_or_init(|| {
            self.source_file
                .as_deref()
                .map(Symbol::intern)
                .or(self.code.source_file)
        })
    }

    /// Pre-compute the mapping from positional parameter index to locals slot index.
    ///
    /// Prefers the compiler-baked `code.param_local_slots` (authoritative slots
    /// recorded from `local_map` at emit time — §1.5, no name search). Falls back
    /// to the legacy by-name `locals.position` search only for hand-built code
    /// chunks that never recorded it.
    pub fn precompute_param_local_slots(&mut self) {
        if !self.code.param_local_slots.is_empty() {
            self.param_local_slots = Some(
                self.code
                    .param_local_slots
                    .iter()
                    .map(|&s| s as usize)
                    .collect(),
            );
            self.params_fill_frame = self.compute_params_fill_frame();
            return;
        }
        let mut slots = Vec::new();
        if !self.param_defs.is_empty() {
            for pd in self.param_defs.iter() {
                if pd.named {
                    continue;
                }
                if let Some(slot) = self.code.locals.iter().position(|n| n == &pd.name) {
                    slots.push(slot);
                }
            }
        } else {
            for param in self.params.iter() {
                if let Some(slot) = self.code.locals.iter().position(|n| n == param) {
                    slots.push(slot);
                }
            }
        }
        if !slots.is_empty() {
            self.param_local_slots = Some(slots);
        }
        self.params_fill_frame = self.compute_params_fill_frame();
    }

    /// Whether the positional parameters occupy slots `0..n` and are the only
    /// locals — see [`Self::params_fill_frame`].
    fn compute_params_fill_frame(&self) -> bool {
        let Some(slots) = self.param_local_slots.as_ref() else {
            return false;
        };
        !slots.is_empty()
            && slots.len() == self.code.locals.len()
            && slots.iter().enumerate().all(|(i, &s)| s == i)
    }

    /// Pre-compute the light named-call bind plan (see [`NamedCallPlan`]).
    ///
    /// `named_fast` answers, for a named parameter, whether it is a fast-typed
    /// and/or constant-defaulted scalar the light bind can serve itself, and
    /// its constant default (`Some(None)` for none). It is a parameter because
    /// the plan lives in `runtime`, which this layer does not name.
    pub fn precompute_named_call_plan(
        &mut self,
        named_fast: fn(&crate::ast::ParamDef) -> Option<Option<Value>>,
    ) {
        let named_slurpy = |pd: &ParamDef| FastParamCheck::is_plain_slurpy(pd, '%');
        let array_slurpy = |pd: &ParamDef| FastParamCheck::is_plain_slurpy(pd, '@');
        if !self
            .param_defs
            .iter()
            .any(|pd| pd.named || named_slurpy(pd))
        {
            return;
        }
        let slot_of = |name: &str| self.code.locals.iter().position(|n| n == name);
        // A slot's bound value must be mirrored into the overlay env when a
        // name-based reader exists for it (same compile-time analysis the
        // body's SetLocal flush uses); a param with no slot is env-only.
        let needs_env_of = |slot: Option<usize>| match slot {
            Some(s) => self.code.needs_env_sync.get(s).copied().unwrap_or(true),
            None => true,
        };
        let mut params = Vec::with_capacity(self.param_defs.len());
        let mut positional_count = 0usize;
        let deferrable =
            crate::opcode::default_prologue_scan::light_named_default_deferrable(&self.param_defs);
        for (pd_idx, pd) in self.param_defs.iter().enumerate() {
            if named_slurpy(pd) {
                let slot = slot_of(&pd.name);
                params.push(LightParamBind::NamedSlurpy {
                    slot,
                    needs_env: needs_env_of(slot),
                });
                continue;
            }
            if array_slurpy(pd) {
                let slot = slot_of(&pd.name);
                params.push(LightParamBind::ArraySlurpy {
                    slot,
                    needs_env: needs_env_of(slot),
                });
                continue;
            }
            if !pd.named {
                positional_count += 1;
                let slot = slot_of(&pd.name);
                params.push(LightParamBind::Positional(PositionalParamBind {
                    slot,
                    needs_env: needs_env_of(slot),
                    // A positional is required unless explicitly optional
                    // (`$x?`) or defaulted (`pd.required` is the NAMED `!`
                    // marker and is false for a plain `$x`).
                    required: !pd.optional_marker && pd.default.is_none(),
                }));
                continue;
            }
            // `:@l` / `:%h` / `:&c` are stored with their sigil; the caller's
            // Pair key is the bare name.
            let match_key = pd
                .name
                .strip_prefix('@')
                .or_else(|| pd.name.strip_prefix('%'))
                .or_else(|| pd.name.strip_prefix('&'))
                .unwrap_or(&pd.name);
            let match_key = match_key
                .strip_prefix('!')
                .or_else(|| match_key.strip_prefix('.'))
                .or_else(|| match_key.strip_prefix('*'))
                .unwrap_or(match_key);
            // `:$` answers to the empty name (`'' => v` out of a hash).
            let match_key = if crate::ast::is_anonymous_param_name(&pd.name) {
                String::new()
            } else {
                match_key.to_string()
            };
            let slot = slot_of(&pd.name);
            let fast = named_fast(pd);
            let fill_from_slot = crate::ast::default_reads_earlier_param(&self.param_defs, pd)
                // An earlier named one must hold its final value when this
                // default is read: not one the prologue fills in later.
                .filter(|earlier| {
                    !earlier.named
                        || params
                            .iter()
                            .zip(self.param_defs.iter())
                            .any(|(bind, def)| {
                                std::ptr::eq(def, *earlier)
                                    && matches!(bind, LightParamBind::Named(n) if !n.deferred)
                            })
                })
                .and_then(|earlier| slot_of(&earlier.name));
            let mut alias_keys = Vec::new();
            let mut alias_binds = Vec::new();
            if let Some(ref sub_params) = pd.sub_signature {
                // A named alias can chain: `:type(:class($kind))` nests further
                // renames. Walk every level so all caller-facing alias keys
                // (`class`) match and the innermost variable (`$kind`, the one
                // the body reads) is bound. A worklist avoids recursion here.
                let mut worklist: Vec<&crate::ast::ParamDef> = sub_params.iter().collect();
                let mut idx = 0;
                while idx < worklist.len() {
                    let sub_pd = worklist[idx];
                    idx += 1;
                    if sub_pd.named {
                        alias_keys.push(
                            sub_pd
                                .name
                                .strip_prefix(':')
                                .unwrap_or(&sub_pd.name)
                                .to_string(),
                        );
                    }
                    // Only a LEAF of the rename chain names a body variable.
                    // In `:mil(:milli(:$millis))` the caller may pass `mil`,
                    // `milli` or `millis` (all become alias_keys above), but
                    // inside the body only `$millis` exists — the intermediate
                    // alias names (`mil`, `milli`, which themselves carry a
                    // sub-signature) must NOT be bound as body variables, else
                    // they shadow a same-named outer constant/lexical. A leaf
                    // with no further sub-signature is the real variable
                    // (`$millis`, or the `$a`/`$b` of a destructuring sig).
                    if sub_pd.sub_signature.is_none() {
                        let leaf_slot = slot_of(&sub_pd.name);
                        alias_binds.push((
                            sub_pd.name.clone(),
                            leaf_slot,
                            Symbol::intern(&sub_pd.name),
                            needs_env_of(leaf_slot),
                        ));
                    }
                    if let Some(ref nested) = sub_pd.sub_signature {
                        worklist.extend(nested.iter());
                    }
                }
            }
            let mut outer_alias_keys = Vec::new();
            if let Some(ref outer) = pd.outer_sub_signature {
                for outer_pd in outer {
                    outer_alias_keys.push(
                        outer_pd
                            .name
                            .trim_start_matches(|c: char| "$@%&".contains(c))
                            .to_string(),
                    );
                }
            }
            let rename = pd.named_alias && pd.sub_signature.is_some();
            let deferrable = deferrable.get(pd_idx).copied().unwrap_or(false);
            // A plain rename's constant default (`:tol(:$t) = 1e-15`) binds
            // its leaf as is; `named_fast` plans no rename.
            let typed_fast = fast.is_some();
            let fill = match fast.flatten() {
                Some(fill) => Some(fill),
                None if rename && deferrable => pd
                    .default
                    .as_ref()
                    .and_then(CompiledFunction::constant_default_value),
                None => None,
            };
            params.push(LightParamBind::Named(NamedParamBind {
                match_key_sym: Symbol::intern(&match_key),
                match_key,
                slot,
                needs_env: needs_env_of(slot),
                required: pd.required,
                alias_keys,
                alias_binds,
                rename,
                outer_alias_keys,
                typed: pd.type_constraint.is_some() && typed_fast,
                deferred: deferrable && fill.is_none() && fill_from_slot.is_none(),
                fill,
                fill_from_slot,
                coerces: pd
                    .type_constraint
                    .as_deref()
                    .is_some_and(|tc| inline_param_admission::identity_coercion_base(tc).is_some()),
            }));
        }
        self.named_call_plan = Some(Box::new(NamedCallPlan {
            params,
            uses_arg_array: self.code.locals.iter().any(|n| n == "@_"),
            positional_count,
            named_slurpy: self.param_defs.iter().any(named_slurpy),
            array_slurpy: self.param_defs.iter().any(array_slurpy),
        }));
    }

    /// Detect whether the function body contains inner sub declarations or closures.
    pub fn detect_inner_subs(&mut self) {
        let has_closures = !self.code.closure_compiled_codes.is_empty();
        let has_other = self.code.ops.iter().any(|op| {
            // A frame-lexical routine (ADR-0113) is not an inner sub in
            // this sense: it is never registered, and every local it can
            // read by name is kept env-synced by `compute_needs_env_sync`
            // (its `RegisterDecl` still counts as a lazy body there).
            if let OpCode::RegisterDecl(idx) = op
                && let Some(CompiledDeclPlanRef::Sub(plan)) =
                    self.code.decl_plans.get(*idx as usize)
                && self.code.is_frame_lexical_sub_plan(*plan)
            {
                return false;
            }
            matches!(op, OpCode::RegisterDecl(..) | OpCode::RegisterSubset { .. })
        });
        // A call on a code value (`CallOnValue` / `CallOnCodeVar`) keeps the
        // body off the frameless fast path, but not off the light paths: they
        // give it a frame of its own named after the routine, through which
        // a control exception the called code raises unwinds as through a
        // full-path frame (`name_light_closure_frame`, ADR-20479).
        let calls_code_values = self.code.ops.iter().any(|op| {
            matches!(
                op,
                OpCode::CallOnValue { .. } | OpCode::CallOnCodeVar { .. }
            )
        });
        self.has_inner_subs = has_closures || has_other || calls_code_values;
        self.inner_subs_are_closures = !has_other;
        // A routine declared directly in this body (not inside a nested
        // BlockScope, which restores the registry itself) is lexical to the
        // body and must be unregistered on return unless it escapes.
        self.declares_inner_routines = self.code.declares_inner_routines();
    }

    /// Compute the set of variable names declared locally in this function
    /// (via SetVarDynamic opcode, which is emitted for `my` declarations).
    /// Also includes parameter names. Used to distinguish function-local vars
    /// from captured outer vars in the positional light call path.
    pub fn compute_declared_locals(&mut self) {
        let mut declared: std::collections::HashSet<String> = std::collections::HashSet::new();
        // Parameters are always function-local (including sub-signature params)
        Self::collect_param_names(&self.param_defs, &mut declared);
        for p in self.params.iter() {
            // A sigilless parameter is spelled bare here but declares its term
            // key (ADR-12441), which `collect_param_names` already added.
            let sigilless_only = self
                .param_defs
                .iter()
                .any(|pd| pd.sigilless && pd.name == *p)
                && !self
                    .param_defs
                    .iter()
                    .any(|pd| !pd.sigilless && pd.name == *p);
            if !sigilless_only {
                declared.insert(p.clone());
            }
        }
        // Scan opcodes for SetVarDynamic which marks `my` declarations, and
        // ForLoop which binds its loop parameter(s). A `for` param (`-> $idx`) is
        // callee-local: it is bound by the ForLoop op into env, not via a `my`
        // (SetVarDynamic) or the function signature, so without collecting it here
        // the scoped-overlay return merge would leak the callee's last loop value
        // into a caller lexical of the same name (recursion into a same-named
        // `for` loop that early-returns).
        for op in &self.code.ops {
            match op {
                OpCode::SetVarDynamic { name_idx, .. } => {
                    if let Some(crate::value::ValueView::Str(name)) = self
                        .code
                        .constants
                        .get(*name_idx as usize)
                        .map(crate::value::Value::view)
                    {
                        declared.insert(name.to_string());
                    }
                }
                OpCode::ForLoop(spec) => {
                    if let Some(idx) = spec.param_idx
                        && let Some(crate::value::ValueView::Str(name)) = self
                            .code
                            .constants
                            .get(idx as usize)
                            .map(crate::value::Value::view)
                    {
                        declared.insert(name.to_string());
                    }
                    for name in &spec.multi_param_names {
                        declared.insert(name.clone());
                    }
                }
                // A `my package` and the stub package of a `require` bind their
                // name lexically in the routine's own scope, so the call's
                // return merge must not carry the binding to the caller (#10594).
                OpCode::RegisterPackageMy { name_idx }
                | OpCode::DeclareRequireStub { name_idx } => {
                    if let Some(crate::value::ValueView::Str(name)) = self
                        .code
                        .constants
                        .get(*name_idx as usize)
                        .map(crate::value::Value::view)
                    {
                        // A `my package` is registered under its mangled storage
                        // name (`SubP\0<decl-id>`, ADR-0047) and binds the bare
                        // name to it, which is the key the merge sees.
                        if let Some((bare, _)) = name.split_once('\u{0}') {
                            declared.insert(bare.to_string());
                        }
                        declared.insert(name.to_string());
                    }
                }
                _ => {}
            }
        }
        // A routine-nested sub's free-variable aliases (mutsu#9111) are
        // per-activation locals of this body, bound by `RegisterDecl`: merged
        // back, one call's alias would answer for the caller's.
        for plan in &self.code.sub_decl_plans {
            for alias in &plan.lexsub_free_aliases {
                declared.insert(alias.alias.resolve());
            }
        }
        // A dynamic scalar (`$*X`, a parameter or a `my`) is bound under both
        // env spellings, `*X` and `$*X` (`twigil_dynamic_alias`); the twin is
        // as local as the name (#11348).
        let twins: Vec<String> = declared
            .iter()
            .filter(|n| n.starts_with('*'))
            .map(|n| format!("${n}"))
            .collect();
        declared.extend(twins);
        self.declared_locals = Some(declared.iter().map(|n| Symbol::intern(n)).collect());
    }

    /// Pre-intern the parameter names (see `param_name_syms`) and classify each
    /// parameter's type constraint (see `param_fast_types`).
    ///
    /// Both derive from `param_defs` alone, so they are computed together: every
    /// construction site already calls this once its signature is final, and
    /// keeping them in one place is what stops a new site from remembering the
    /// names and forgetting the tags.
    /// The literal constant a definite return spec names, or `None` when the
    /// spec is anything else (see [`Self::return_definite_const`]). Every
    /// spelling accepted here is one `Interpreter::is_definite_return_spec`
    /// classifies as definite unconditionally -- before any type-registry
    /// lookup -- and one `evaluate_definite_return_value` answers without an
    /// EVAL, so the light path returns exactly what the general path would.
    fn definite_return_const(spec: &str) -> Option<Value> {
        match spec.trim() {
            "Nil" => Some(Value::NIL),
            "True" => Some(Value::TRUE),
            "False" => Some(Value::FALSE),
            s if s
                .strip_prefix('-')
                .unwrap_or(s)
                .starts_with(|c: char| c.is_ascii_digit()) =>
            {
                s.parse::<i64>().ok().map(Value::int)
            }
            _ => None,
        }
    }

    /// The light return check's plan for a declared return type: the base's
    /// [`FastParamCheck`] and, when that classified it, the smiley
    /// (`--> Bool:D` is `Fast { Bool }` plus `Some(Definite)`). Shared by
    /// [`Self::return_fast_type`] and the TRIR chunk of the same routine, so
    /// both check a return value the same way.
    // Cost: O(n), n = the return type's spelling length.
    pub fn return_fast_plan(
        return_type: Option<&str>,
    ) -> (Option<FastParamCheck>, Option<TypeSmiley>) {
        match return_type {
            Some(rt) => {
                let (base, smiley) = TypeSmiley::split(rt);
                match FastParamCheck::of(Some(&base.to_string())) {
                    Some(check) => (Some(check), smiley),
                    None => (None, None),
                }
            }
            None => (None, None),
        }
    }

    pub fn precompute_param_name_syms(&mut self) {
        self.param_name_syms = self
            .param_defs
            .iter()
            .map(|pd| Symbol::intern(&pd.storage_name()))
            .collect();
        // All-or-nothing: a single unclassifiable constraint leaves the vector
        // empty, and the call paths then use the by-name check for every
        // parameter. Such a routine cannot reach the light paths anyway
        // (`is_fast_type_name` gates them), so the fallback is for hand-built
        // chunks, not for a signature mix.
        self.param_fast_types = self
            .param_defs
            .iter()
            .map(|pd| {
                FastParamCheck::of_param(pd)
                    .or_else(|| FastParamCheck::nominal_of_param(pd))
                    // A named `Real() :$v`: the light named bind takes only
                    // a value of the target type (`NamedParamBind::coerces`).
                    .or_else(|| {
                        let tc = pd.type_constraint.as_deref().filter(|_| pd.named)?;
                        FastParamCheck::of_identity_coercion(tc)
                    })
            })
            .collect::<Option<Vec<_>>>()
            .unwrap_or_default();
        let (return_fast_type, return_smiley) = Self::return_fast_plan(self.return_type.as_deref());
        self.return_fast_type = return_fast_type;
        self.return_smiley = return_smiley;
        self.return_definite_const = self
            .return_type
            .as_deref()
            .and_then(Self::definite_return_const);
        self.param_itemize_on_bind = self
            .param_defs
            .iter()
            .map(crate::param_bind_shape::scalar_param_bind)
            .collect();
        self.param_const_fills = self
            .param_defs
            .iter()
            .map(Self::const_fill_for_param)
            .collect();
        self.light_required_positionals =
            Self::compute_light_required_positionals(&self.param_defs, &self.param_const_fills);
        // Set here, not at construction, so it means "the precompute ran and
        // could not reduce every optional to a constant" rather than the
        // weaker "nobody computed it" — see the field's doc comment.
        self.light_full_arity_only =
            self.light_required_positionals.is_none() && !self.param_defs.is_empty();
        self.has_rw_positional_param = self
            .param_defs
            .iter()
            .any(|pd| !pd.named && pd.traits.iter().any(|t| t == "rw"));
        self.has_sigilless_positional_param =
            self.param_defs.iter().any(|pd| !pd.named && pd.sigilless);
        self.has_copy_positional_param = self
            .param_defs
            .iter()
            .any(|pd| !pd.named && pd.traits.iter().any(|t| t == "copy"));
        self.aggregate_positional_params = self
            .param_defs
            .iter()
            .take(64)
            .enumerate()
            .filter(|(_, pd)| FastParamCheck::light_aggregate_sigil(pd).is_some())
            .fold(0, |mask, (i, _)| mask | (1u64 << i));
        // A trailing slurpy is bound as the aggregate parameter it is once the
        // surplus arguments are packed (`pack_light_slurpies`), which needs
        // every parameter to own a slot.
        let count = self.param_defs.len();
        if count <= 64
            && self
                .param_local_slots
                .as_ref()
                .is_none_or(|slots| slots.len() == count)
            && let Some(slurpies) = FastParamCheck::light_trailing_slurpies(&self.param_defs)
        {
            for i in count - slurpies..count {
                self.aggregate_positional_params |= 1u64 << i;
            }
            self.light_required_positionals = Some(count - slurpies);
            self.light_full_arity_only = false;
        }
    }

    /// True if `sym` names a *callee-local* of this function — a parameter, a
    /// `my` declaration, or a `for`-loop parameter. The scoped-overlay return
    /// merge uses this to decide which of the callee's env writes are its own
    /// (dropped with the overlay) and which target a captured outer variable
    /// (merged back into the caller).
    ///
    /// Prefers the precomputed `declared_locals`; a hand-built chunk that never
    /// ran `compute_declared_locals` falls back to the code's own local names,
    /// exactly as the call sites did before.
    #[inline]
    pub fn is_callee_local_sym(&self, sym: Symbol) -> bool {
        if self.is_callee_local_sym_direct(sym) {
            return true;
        }
        // A callee's own typed-lexical metadata (`__mutsu_type::<local>`,
        // written env-scoped by a typed parameter bind or `SetVarTypeScoped`)
        // is frame state: merging it back into the caller env would re-create
        // the cross-frame constraint leak through the env store (see
        // `news/2026-09/type-constraint-global-side-table-retired.md`).
        //
        // Gated on the memoized flag rather than resolving the symbol to a
        // `&str` and `strip_prefix`-ing it: this runs for every key of the
        // return merge, and almost none of them are metadata keys.
        // A callee's own `is default` / `is dynamic` record
        // (`__mutsu_var_default::<local>`, `__mutsu_var_dynamic::<local>`) is
        // its declaration's, too: merged back, a sub's `my $x` shadow mark
        // would erase the caller's `$x is dynamic` (#22155).
        let f = sym.flags();
        if f & (crate::symbol::flags::SHADOW_META | crate::symbol::flags::DECL_META) == 0 {
            return false;
        }
        // `shadow_meta_subject` memoizes the unwrapping: resolving the symbol,
        // re-scanning the prefix and re-interning the suffix (a string hash)
        // ran per metadata key per named call.
        let subject = if f & crate::symbol::flags::SHADOW_META != 0 {
            sym.shadow_meta_subject()
        } else {
            sym.decl_meta_subject()
        };
        subject.is_some_and(|base| self.is_callee_local_sym_direct(base))
    }

    /// [`Self::is_callee_local_sym`] without the `__mutsu_type::` metadata-key
    /// unwrapping — the bare membership test over params / `my` decls / `for`
    /// params.
    #[inline]
    fn is_callee_local_sym_direct(&self, sym: Symbol) -> bool {
        match &self.declared_locals {
            Some(declared) => declared.contains(&sym),
            None if self.code.locals_sym.len() == self.code.locals.len() => {
                self.code.locals_sym.contains(&sym)
            }
            // Unfinalized chunk: `locals_sym` was never computed, so compare by name.
            None => {
                let name = sym.as_str();
                self.code.locals.iter().any(|n| n == name)
            }
        }
    }

    /// Recursively collect parameter names from param_defs, including
    /// sub-signature parameters (e.g. `[$p, *@r]` in array unpacking).
    fn collect_param_names(
        param_defs: &[crate::ast::ParamDef],
        declared: &mut std::collections::HashSet<String>,
    ) {
        for pd in param_defs {
            declared.insert(pd.storage_name().into_owned());
            // A type capture (`::T`, `::T $x`) binds `T` (and its bound
            // marker) in the routine's own scope: a caller's same-named
            // capture must not see the callee's binding (#13568).
            if let Some(cap) = &pd.type_capture {
                declared.insert(cap.clone());
                declared.insert(crate::meta_ns::MetaNs::TypeCaptureBound.owned_key_for_str(cap));
            }
            if let Some(ref sub_sig) = pd.sub_signature {
                Self::collect_param_names(sub_sig, declared);
            }
        }
    }
}

#[cfg(test)]
mod compiled_fns_identity {
    use super::*;

    // The whole soundness argument for the dispatch cache (ADR-0066) rests on
    // one property of this token: `fns.id() == slot.fns_id` implies `fns` is the
    // very table the cached address was taken from AND that it has not been
    // mutated since. These pin both halves.

    fn dummy() -> CompiledFunction {
        CompiledFunction {
            code: Arc::new(CompiledCode::new()),
            frame_needs_memo: Default::default(),
            positional_prologue_memo: Default::default(),
            source_file: None,
            params: Default::default(),
            param_defs: Default::default(),
            return_type: None,
            return_spec_capture_free: false,
            return_spec_cache: Default::default(),
            fingerprint: 1,
            is_hidden_from_backtrace: false,
            empty_sig: false,
            is_rw: false,
            is_cached: false,
            is_raw: false,
            uses_return_rw: false,
            keeps_returned_proxy: false,
            has_rw_positional_param: false,
            has_sigilless_positional_param: false,
            has_copy_positional_param: false,
            aggregate_positional_params: 0,
            param_local_slots: None,
            params_fill_frame: false,
            has_inner_subs: false,
            inner_subs_are_closures: false,
            declares_inner_routines: false,
            captured_fatal_mode: false,
            named_call_plan: None,
            deprecated_info: None,
            trir: None,
            multi_trir: None,
            declared_locals: None,
            param_name_syms: Vec::new(),
            param_fast_types: Vec::new(),
            param_itemize_on_bind: Vec::new(),
            param_const_fills: Vec::new(),
            light_required_positionals: None,
            light_full_arity_only: false,
            return_fast_type: None,
            return_smiley: None,
            return_definite_const: None,
            package: "GLOBAL".to_string(),
            compiled_fns: None,
            memo_cache: std::sync::Arc::new(std::sync::Mutex::new(Vec::new())),
            package_sym_cache: std::sync::OnceLock::new(),
            source_file_sym_cache: std::sync::OnceLock::new(),
            package_routine_scoped_cache: std::sync::OnceLock::new(),
            outer_var_reads_cache: std::sync::OnceLock::new(),
            names_self_or_closes_cache: std::sync::OnceLock::new(),
        }
    }

    #[test]
    fn a_never_mutated_table_has_no_identity() {
        // Several dispatch paths build an empty scratch table; none of them may
        // ever validate a cached address, so they must all read as "no id".
        assert_eq!(CompiledFns::default().id(), 0);
        assert_eq!(CompiledFns::default().clone().id(), 0);
        assert_eq!(CompiledFns::default().id(), CompiledFns::default().id());
    }

    #[test]
    fn every_mutation_draws_a_fresh_id() {
        let k = crate::sym!("f");
        let mut fns = CompiledFns::default();
        fns.insert(k, dummy());
        let after_first = fns.id();
        assert_ne!(after_first, 0, "a populated table has an identity");

        // A second insert of the SAME key -- the body-swap case the fingerprint
        // re-check used to cover -- must still retire cached addresses.
        fns.insert(k, dummy());
        assert_ne!(fns.id(), after_first, "insert re-draws the token");

        let after_second = fns.id();
        fns.extend(std::iter::empty());
        assert_ne!(fns.id(), after_second, "extend re-draws the token");

        let after_extend = fns.id();
        fns.retain(|_, _| true);
        assert_ne!(fns.id(), after_extend, "retain re-draws the token");
    }

    #[test]
    fn a_clone_is_a_different_table() {
        // A clone has its own storage, so an address into the original must not
        // validate against it.
        let mut fns = CompiledFns::default();
        fns.insert(crate::sym!("g"), dummy());
        let copy = fns.clone();
        assert_ne!(copy.id(), fns.id());
        assert_ne!(copy.id(), 0);
    }

    #[test]
    fn ids_are_never_reused() {
        // Uniqueness across the process is what rules out an ABA: a table that
        // has been dropped can never have its id turn up on a live one.
        let mut seen = std::collections::HashSet::new();
        for _ in 0..64 {
            let mut fns = CompiledFns::default();
            fns.insert(crate::sym!("h"), dummy());
            assert!(
                seen.insert(fns.id()),
                "id {} was handed out twice",
                fns.id()
            );
        }
    }

    #[test]
    fn cache_ways_are_a_power_of_two() {
        // `CallIcSlot::way` masks instead of dividing, which is only an index if
        // the table size is a power of two.
        assert!(CALL_IC_WAYS.is_power_of_two());
        assert!(CallIcSlot::way(crate::sym!("anything")) < CALL_IC_WAYS);
    }
}

/// Whether `nqp::` op `id` names a lexical of the running frame by a runtime
/// string: any `getlex*`/`bindlex*`/`bindlexdyn`/`curlexpad`/`ctx` (or, with `binds_only`,
/// just the ops that can write one: the `bindlex*` writers and the
/// `getlexref_*` references, which are written through later).
// Cost: O(1).
impl CompiledCode {
    /// Whether `sym` is a free variable an enclosing routine declares
    /// (`routine_scoped_free`): that routine's binding, which shadows the
    /// module's same-named file-scope, package-block and `our` stores.
    // Cost: O(f), f = |routine_scoped_free| (0 outside a routine).
    #[inline]
    pub fn is_routine_scoped_free(&self, sym: Symbol) -> bool {
        !self.routine_scoped_free.is_empty() && self.routine_scoped_free.contains(&sym)
    }

    /// Whether this code, or a closure nested in it, can write a lexical of
    /// this frame by a runtime name: `nqp::bindlex*` (or a `getlexref_*`
    /// reference), `EVAL`/`EVALFILE` (whose code may assign any visible
    /// name) or a symbolic store (`::('$x') = ...`). One rule for every such
    /// writer, rather than a list of ops per call site (#12753).
    // Cost: O(o), o = ops of this code and its nested closures.
    fn writes_lexical_by_name(&self) -> bool {
        self.ops.iter().any(|op| match op {
            OpCode::NqpOp { id, .. } => nqp_op_names_lexical(*id, true),
            OpCode::SymbolicDerefStore(_) | OpCode::IndirectTypeLookupStore => true,
            // `MY::<$x> = v` / `MY::{$k} = v` (`PROCESS::` writes a dynamic).
            OpCode::IndexAssignPseudoStashNamed { stash_name_idx, .. }
            | OpCode::IndexAssignPseudoStashKeyed { stash_name_idx } => matches!(
                self.constants.get(*stash_name_idx as usize).map(Value::view),
                Some(ValueView::Str(stash)) if stash.trim_end_matches(':') == "MY"
            ),
            OpCode::CallFunc { name_idx, .. } | OpCode::CallFuncNamed { name_idx, .. } => matches!(
                self.constants.get(*name_idx as usize).map(Value::view),
                Some(ValueView::Str(name)) if matches!(name.as_str(), "EVAL" | "EVALFILE")
            ),
            OpCode::CallMethod { name_idx, .. } | OpCode::CallMethodMut { name_idx, .. } => {
                matches!(
                    self.constants.get(*name_idx as usize).map(Value::view),
                    Some(ValueView::Str(name)) if compiles_in_caller_scope(name.as_str())
                )
            }
            _ => false,
        }) || self
            .closure_compiled_codes
            .iter()
            .any(|c| c.writes_lexical_by_name())
    }
}

/// Whether the method `name` compiles its string invocant in the scope of the
/// call, reading (and, in a `BEGIN`, writing) that scope's lexicals by name:
/// `$code.EVAL`, `$code.AST`.
// Cost: O(1).
pub fn compiles_in_caller_scope(name: &str) -> bool {
    matches!(name, "EVAL" | "AST")
}

fn nqp_op_names_lexical(id: u16, binds_only: bool) -> bool {
    let name = crate::nqp_op_ids::nqp_op_name(id);
    matches!(
        name,
        "bindlex"
            | "bindlex_i"
            | "bindlex_n"
            | "bindlex_s"
            | "getlexref_i"
            | "getlexref_n"
            | "getlexref_s"
    ) || (!binds_only
        && matches!(
            name,
            "getlex"
                | "getlex_i"
                | "getlex_n"
                | "getlex_s"
                | "getlexouter"
                | "bindlexdyn"
                | "curlexpad"
                | "ctx"
        ))
}

/// What a `SmartMatchExpr` op's RHS can read by name, settled once per chunk
/// (see [`CompiledCode::smartmatch_rhs_names`]).
#[derive(Debug, Default)]
pub struct SmartMatchRhsNames {
    /// The variables its regex literals, substitution patterns and
    /// replacements name.
    pub sync: Vec<String>,
    /// The variables its adverbed regex literals (`m:i/$re/`) name.
    pub adverb: Vec<String>,
}

/// What a regex literal's pattern text says about evaluating it, settled once
/// per chunk (see [`CompiledCode::regex_literal_facts`]): both are pure
/// functions of the constant pattern, which `capture_regex_closure` used to
/// scan on every execution.
#[derive(Debug, Default, Clone, Copy)]
pub struct RegexLiteralFacts {
    /// The pattern interpolates a string as regex source (`<{ ... }>`).
    pub has_eval_block: bool,
    /// The pattern embeds code (`$( )`, `<{ }>`, or a `{ }` block that is not
    /// a quantifier range).
    pub has_code: bool,
    /// Matching the literal's source tree can run no user code
    /// (`RegexTree::runs_no_user_code`); `false` when it has no tree.
    pub runs_no_user_code: bool,
}
