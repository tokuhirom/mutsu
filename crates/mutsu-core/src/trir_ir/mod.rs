//! The TRIR instruction set and chunk layout (ADR-0110), as data.
//!
//! A `CompiledFunction` carries its TRIR chunk and a `CompiledCode` its
//! `CallTrir` sites, so the bytecode names these types. They are defined
//! here, below `opcode`, and the code that compiles, links and runs them
//! stays in `trir`, which re-exports them (#10779, ADR-10779 D6).

use crate::symbol::Symbol;
use crate::value::Value;

pub mod forward;
pub mod loop_heat;
mod op;
pub use forward::TrForward;
pub use op::{TrCmp, TrOp};

/// A callee resolved at compile time (ADR-0110 §3.3's static linkage): the
/// chunk itself, not a name to look it up by.
///
/// The link used to be only `key` + `fingerprint`, looked up at run time in
/// whatever `CompiledFns` the executing frame had in hand. For a routine in
/// a module that table is the routine's OWN nested-sub table
/// (`vm_call_dispatch.rs`), which does not contain its siblings — so every
/// statically linked call inside a module missed, bailed, and re-ran the
/// routine untyped (#9072). The chunk is immutable and the key names one
/// body, so holding it is exactly what "resolved at compile time" means.
///
/// Linking only ever points at a routine declared EARLIER in the same
/// compile (a forward or self reference is a generic call), so these `Arc`s
/// cannot form a cycle.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrLink {
    /// The callee's `CompiledFns` key, as its declaration produced it.
    pub key: Symbol,
    /// The callee's body fingerprint at compile time.
    pub fingerprint: u64,
    /// The callee's chunk.
    pub chunk: std::sync::Arc<TrChunk>,
    /// The package the callee's body resolves names in
    /// (`entry::trir_body_package`), settled when it was linked.
    pub pkg: Option<Symbol>,
}

/// The kind of a TRIR slot or operand, as the compiler proved it.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum TrKind {
    /// A native `int`: a raw `i64` in the int bank.
    Int,
    /// A native `num`: an `f64` carried through the int bank as `to_bits`.
    Num,
    /// Anything boxed — a `str` parameter, an untyped `my $x`, a list. Lives
    /// in the interpreter's own `Value` frame/stack.
    Obj,
}

impl TrKind {
    /// True when values of this kind live in the int bank.
    #[inline]
    pub fn is_native(self) -> bool {
        matches!(self, TrKind::Int | TrKind::Num)
    }

    /// Box a word read from a native argument slot.
    // Cost: O(1).
    pub fn box_native(self, bits: i64) -> Value {
        if self == TrKind::Num {
            Value::num(f64::from_bits(bits as u64))
        } else {
            Value::int(bits)
        }
    }

    /// Restore a native argument slot after an `is rw` call.
    // Cost: O(1).
    pub fn unbox_native(self, value: &Value) -> Option<i64> {
        if self == TrKind::Num {
            value.as_num().map(|number| number.to_bits() as i64)
        } else {
            match value.view() {
                crate::value::ValueView::Int(number) => Some(number),
                crate::value::ValueView::Bool(boolean) => Some(i64::from(boolean)),
                _ => None,
            }
        }
    }
}

/// How one argument of a call inside a TRIR body is supplied.
///
/// The distinction that matters is whether the argument NAMES A VARIABLE the
/// callee might write (through an `is rw` parameter) or is merely a computed
/// value. For a resolved TRIR callee the signature settles it at compile
/// time; for a generic one it cannot, so a named variable is passed as a
/// container and read back — the ordinary path's `WrapVarRef` reduced to what
/// TRIR's own slots can express.
#[derive(Debug, Clone, Copy, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum TrArg {
    /// Already evaluated onto the operand stack of this kind's bank.
    Value(TrKind),
    /// This frame's native slot.
    Native(u16, TrKind),
    /// This frame's boxed slot.
    Obj(u16),
    /// A native reference this frame already holds — its own `is rw`
    /// parameter, handed on.
    Ref(u16, TrKind),
    /// This frame's free variable (an index into the chunk's `outers`),
    /// passed by variable to a generic callee: an `is rw` parameter binds
    /// the variable's store-owned cell, anything else its value (#10372).
    Outer(u16),
}

/// Who a call inside a TRIR body reaches.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum TrCallee {
    /// Another TRIR routine, resolved at compile time exactly as a
    /// [`TrCallSite`] resolves one.
    Trir(TrLink),
    /// Anything else, dispatched by name through the ordinary machinery.
    Generic,
}

/// One call inside a TRIR body.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrInnerCall {
    pub callee: TrCallee,
    /// The callee's name — the dispatch key for a generic call, and the
    /// wrapper-table probe for a resolved one.
    pub name: Symbol,
    /// The arguments, in signature order.
    pub args: Vec<TrArg>,
    /// The variables `args` passes by variable, as `(position, name)`: what a
    /// parameter bound to one answers for `.VAR.name`.
    pub arg_names: Box<[(u8, Symbol)]>,
    /// Positions supplied by native declarations, as on a VM call site.
    pub native_args: u32,
    /// The kind the call leaves on a bank.
    pub result: TrKind,
    /// The source line of the statement the call is written in, adopted as
    /// the current line before the call runs (0: none recorded), as the VM
    /// adopts its per-instruction line at a call (`sync_source_line`). A
    /// `die` the callee raises, and a caller frame a backtrace lists, then
    /// report the line in this body, not the line of whatever called it
    /// (#18080).
    pub line: u32,
    /// For a `CallGen` site: the routine its name lexically denotes, when
    /// the declaring block proved it, and the link the first call made to
    /// it (ADR-19656, `forward.rs`).
    pub forward: forward::TrForward,
}

/// One pre-resolved outer lexical (ADR-0110 §3.1).
///
/// Stage 1 resolves the NAME once per routine invocation rather than once per
/// access — `nom-ws`'s `GetGlobal("ws")` runs per loop iteration today. The
/// resolution result is additionally memoized on the routine across calls,
/// keyed by `LexicalState::unit_lexical_gen`, so a steady
/// state pays one integer comparison.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrOuter {
    /// The free variable's name, sigil-less, exactly as `GetGlobal` spells it.
    pub name: Symbol,
    /// Whether the body assigns it (`TrOp::StoreOuter`, ADR-20992 B.3). Such
    /// a variable is admitted only when it resolves to a shared cell, so the
    /// write is the one the untyped path makes; any other binding declines
    /// the call at its seed, before the body runs.
    pub written: bool,
}

/// One TRIR parameter's binding plan.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrParam {
    /// Slot the bound value goes to — a native slot when `kind.is_native()`,
    /// a boxed slot otherwise.
    pub slot: u16,
    pub kind: TrKind,
    /// `is rw`. Only a native parameter may be `is rw` in Stage 1; the callee
    /// reads the caller's slot in, and writes it back on every exit
    /// (`trir::entry`).
    pub is_rw: bool,
    /// The declared type's spelling, for the boundary coercion's error
    /// message. Empty when unconstrained.
    pub type_name: crate::static_str::StaticStr,
    /// A nominal type constraint on a boxed parameter (`Uni:D \codes`),
    /// checked at bind time with the general binder's own type test. A
    /// failed check declines the TRIR call, so the untyped path raises the
    /// error the program should see.
    pub check: Option<TrParamCheck>,
    /// What binding does to a boxed argument's itemization, as every other
    /// binder does it: `f((1, 2))` binds a plain `$l` as one item.
    pub bind: crate::param_bind_shape::ScalarParamBind,
    /// A sigilless parameter (`\codes`). It binds the caller's CONTAINER
    /// when handed a variable, which a boxed slot holding a value cannot
    /// stand in for, so every door declines such an argument and admits
    /// only a computed value.
    pub sigilless: bool,
    /// For a sigilless parameter: every read of it in the body runs before
    /// anything that could change a caller's variable (see
    /// `TrirCompiler::mark_sigilless_value_at_entry`). Binding the value the
    /// argument holds at entry is then indistinguishable from binding its
    /// container, so the doors admit a variable argument too.
    pub value_at_entry: bool,
    /// An untyped routine parameter, implicitly `Any`: a `Mu`-only argument
    /// declines the call, so the untyped path raises (#10878). A block's
    /// parameter is implicitly `Mu` and never sets this.
    pub implicit_any: bool,
}

impl TrParam {
    /// Whether a junction bound here threads the call instead. A parameter
    /// with a written type has a check, which its binder settles.
    // Cost: O(1).
    pub fn threads_junction(&self) -> bool {
        self.implicit_any && self.kind == TrKind::Obj
    }
}

/// A boxed parameter's nominal type check.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrParamCheck {
    /// The constraint without its smiley (`Uni` for `Uni:D`).
    pub base: String,
    /// `Some(true)` for `:D`, `Some(false)` for `:U`, `None` for neither.
    pub defined: Option<bool>,
}

/// One method call inside a TRIR body (`TrOp::MethodGen`).
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrMethodCall {
    pub name: Symbol,
    /// Positional arguments after the receiver.
    pub arity: u8,
    /// The call's source line, as [`TrInnerCall::line`].
    pub line: u32,
}

/// A compile-time-resolved call to a TRIR routine (ADR-0110 §3.3).
///
/// The whole of `nom-ws($text, $pos)` — the callee, the callee's signature,
/// and where each argument lives — is known where the call is written, so
/// [`crate::opcode::OpCode::CallTrir`] carries an index into this table and
/// nothing else. No name is resolved, no dispatch key is built, no argument
/// is pushed, and no `is rw` container is minted: the arguments are read
/// straight out of the caller's own frame slots and the `is rw` result is
/// written straight back to them.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrCallSite {
    /// The callee, resolved when the site was compiled. Re-checked per call
    /// against the table in hand (`TrLink::current_in`), so a routine that
    /// has since been replaced falls back instead of running the wrong chunk;
    /// a `.wrap`ped one is caught by the wrapper-table probe.
    pub link: TrLink,
    /// The callee's name, for the cold fallback and for error messages.
    pub name: Symbol,
    /// The CALLER's local slot holding each positional argument, in signature
    /// order. A call site whose arguments are not all plain caller lexicals is
    /// not compiled to a `CallTrir` at all.
    pub arg_slots: Vec<u32>,
    /// The replaced `CallFunc`'s `static_arg_types` (every argument is a
    /// variable declared with a type): published by the by-name fallback so a
    /// binding failure reports the same exception the untyped call would.
    pub static_arg_types: bool,
    /// Each argument's declared type when some argument is a typed variable
    /// (`StaticCallSite::var_types`); empty otherwise.
    pub static_var_types: Vec<Option<String>>,
}

/// A routine compiled to TRIR.
#[derive(Debug, Clone)]
pub struct TrChunk {
    /// This chunk's identity, for the interpreter's per-chunk free-variable
    /// cache. A monotonic counter rather than the chunk's ADDRESS: a dropped
    /// `CompiledFunction` (an `EVAL`, an on-the-fly compile) frees its chunk,
    /// and the allocator may hand the same address to the next one — which
    /// would silently serve one routine's cached bindings to another.
    pub id: u64,
    pub ops: Vec<TrOp>,
    /// Boxed constants the ops index.
    pub constants: Vec<Value>,
    /// Number of native (int/num) slots this frame needs.
    pub n_native: u16,
    /// Number of boxed slots this frame needs.
    pub n_obj: u16,
    /// Positional parameters, in signature order.
    pub params: Vec<TrParam>,
    /// Free variables resolved at entry.
    pub outers: Vec<TrOuter>,
    /// The routine's name, for error messages.
    pub name: Symbol,
    /// The calls this body makes, indexed by `CallTr`/`CallGen`.
    pub calls: Vec<TrInnerCall>,
    /// The method calls this body makes, indexed by `MethodGen`.
    pub methods: Vec<TrMethodCall>,
    /// The file the routine was declared in, for its `routine_stack` frame
    /// (`routine_frame.rs`). Known only once the function is stamped.
    pub def_file: std::sync::OnceLock<crate::symbol::Symbol>,
    /// Whether calls to this routine omit its frame from backtraces.
    pub is_hidden_from_backtrace: bool,
    /// The declared nominal return type (`--> Bool:D`) a returned value is
    /// checked against, with the light return check's plan for it
    /// (`CompiledFunction::return_fast_plan`). Only a type that check
    /// serves by itself (`Interpreter::is_fast_return_type_name`) is
    /// admitted; `--> Nil` and a definite constant are compiled into the
    /// ops instead, and every other return type declines the routine.
    pub return_check: Option<TrReturnCheck>,
    /// The callees inlined into this body (ADR-8673 D2), indexed by
    /// [`TrOp::InlineEnter`], [`TrOp::InlineReturn`] and
    /// [`TrOp::InlineReseed`].
    pub inline_regions: Vec<TrInlineRegion>,
    /// Slots that hold an inlined callee's read-only parameter: a call that
    /// passes one on hands over its value, never its container, exactly as
    /// the callee's own frame did ([`TrChunk::is_readonly_param_slot`]).
    pub readonly_slots: Vec<(u16, TrKind)>,
    /// Per [`TrOp::ShiftCopyRun`] (indexed by its `plan`): bit `c` is set
    /// when codepoint `c` (below 128) walks the loop's tests to the push,
    /// so the run copies an ASCII codepoint with one bit test
    /// (`peephole_copy_loop.rs`).
    pub copy_masks: Vec<u128>,
    /// The frame-lexical routines (ADR-0113) this body calls by bare name
    /// through a `CallGen` site: a sibling `my sub` of the routine that
    /// declares this one, which is in no registry, so the by-name dispatch
    /// would not reach it. Filled by the declaring routine's
    /// frame-lexical pass, as for the bytecode chunk's
    /// `CompiledCode::lexical_routines`; unset for almost every chunk. Set
    /// in place, once: the chunk is already shared (the forward-link queue
    /// holds it) when the pass runs.
    pub lexical_routines: std::sync::OnceLock<Vec<crate::opcode::FrameLexicalRef>>,
    /// The closure templates [`TrOp::MakeClosure`] builds from (ADR-20992
    /// B.6), indexed by its operand. Empty for almost every chunk.
    pub closures: Vec<TrClosure>,
    /// Per [`TrOp::MethodGen`] site (indexed like `methods`): the method-table
    /// row a 0-argument call on an inert scalar receiver resolved to, for one
    /// registry write generation (`Interpreter::trir_scalar_row_lane`). Not
    /// encoded: a decoded or cloned chunk starts cold.
    pub method_sites: crate::value::MethodSiteCaches,
    /// The resolved return type of the last call, when
    /// [`TrReturnCheck::cached_package`] is set (ADR-21102 §2.5). Not
    /// serialized: a decoded chunk starts cold.
    pub return_cache: crate::opcode::ReturnSpecCache,
    /// How much this routine's integer loops have run, and whether it now
    /// runs as bytecode for a loop kernel. Not serialized.
    pub loop_heat: loop_heat::LoopHeat,
}

/// A capture-free closure literal of a TRIR body (ADR-20992 B.6).
///
/// `code` is a self-contained mini chunk: `stmt_pool[0]` is the closure's
/// `Stmt::SubDecl` and `closure_compiled_codes[0]` its compiled body, both
/// copied from the template the routine's bytecode compile produced. It
/// holds no reference back into that compile, so the precomp cache encodes
/// it whole and a cache hit restores it.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrClosure {
    pub code: std::sync::Arc<crate::opcode::CompiledCode>,
    /// The closure is a WhateverCode (`*.key`), not a pointy block.
    pub is_whatever_code: bool,
}

/// One callee inlined into a TRIR body (ADR-8673 D2).
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrInlineRegion {
    /// The callee, as a `CallTr` to it would have linked it: re-checked on
    /// entry, so a replaced or wrapped callee bails as the call would.
    pub link: TrLink,
    /// The callee's name, for the wrapper check.
    pub name: Symbol,
    /// The source line of the statement the inlined call is written in, as
    /// [`TrInnerCall::line`]: adopted on entry, so the callee's
    /// routine-stack entry records it as its call site (#22111).
    pub line: u32,
    /// Where the arguments are, in signature order, when a parameter is
    /// implicitly `Any`: a junction there threads the call, which the inlined
    /// body cannot. Empty otherwise.
    pub args: Vec<TrArg>,
}

/// A TRIR routine's declared return type and its precomputed check plan.
#[derive(Debug, Clone, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct TrReturnCheck {
    /// The return type as written (`Bool:D`).
    pub spec: String,
    /// The base's tag-check plan.
    pub fast: Option<crate::opcode::FastParamCheck>,
    /// The definiteness smiley, when `fast` classified the base.
    pub smiley: Option<crate::opcode::TypeSmiley>,
    /// The routine's declaring package when the spec is one the tag check
    /// cannot classify and whose resolution needs no env: the check then
    /// resolves it through [`TrChunk::return_cache`] under this package
    /// (ADR-21102 §2.5).
    pub cached_package: Option<Symbol>,
    /// The type `spec` names where the routine is declared
    /// (`CompiledCode::return_written_type`).
    pub written: Option<String>,
    /// The line of the body's last statement, where a failed check is
    /// reported; `0` when unknown.
    pub line: u32,
}

/// The next chunk identity. Wrapping is unreachable in practice (a program
/// would have to compile 2^64 routines), and `TrChunk` ids are only ever
/// compared for equality within one process.
pub fn next_chunk_id() -> u64 {
    use std::sync::atomic::{AtomicU64, Ordering};
    static NEXT: AtomicU64 = AtomicU64::new(1);
    NEXT.fetch_add(1, Ordering::Relaxed)
}

impl TrChunk {
    /// The frame-lexical routine a `CallGen` to `name` denotes, if any.
    // Cost: O(1) for a chunk that calls none; else O(r), r = its
    // frame-lexical callees.
    #[inline]
    pub fn lexical_routine(&self, name: Symbol) -> Option<crate::opcode::FrameLexicalRef> {
        self.lexical_routines
            .get()?
            .iter()
            .find(|r| r.name == name)
            .copied()
    }

    /// Whether `slot` of `kind` holds one of this routine's readonly (not
    /// `is rw`) parameters. A parameter's slot is never reused (every TRIR
    /// binding gets a fresh one), so the slot identifies it exactly.
    // Cost: O(p), p = parameters.
    pub fn is_readonly_param_slot(&self, slot: u16, kind: TrKind) -> bool {
        self.params
            .iter()
            .any(|p| !p.is_rw && p.slot == slot && p.kind == kind)
            || self.readonly_slots.contains(&(slot, kind))
    }

    /// Whether `MUTSU_TRIR=off` has switched TRIR off for this process.
    ///
    /// The A/B tool of ADR-0110 §5: with it set, every eligible routine
    /// declines and takes the untyped path, so the differential test in
    /// `t/vm/trir/` can run each signature shape through both and assert the
    /// results and exception types are identical.
    pub fn enabled() -> bool {
        use std::sync::OnceLock;
        static ON: OnceLock<bool> = OnceLock::new();
        *ON.get_or_init(|| {
            !crate::opcode::frame_needs::full_frames()
                && !matches!(
                    std::env::var("MUTSU_TRIR").as_deref(),
                    Ok("off") | Ok("0") | Ok("false")
                )
        })
    }
}

/// Whether `MUTSU_TRIR_INLINE=0` has turned inlining off.
// Cost: O(1) after the first call.
pub fn inlining_enabled() -> bool {
    static ON: std::sync::OnceLock<bool> = std::sync::OnceLock::new();
    *ON.get_or_init(|| std::env::var("MUTSU_TRIR_INLINE").map_or(true, |v| v != "0"))
}

/// The part of the precompilation cache key that inlining decides
/// (ADR-8673 D2): a compiled chunk carries its inlined callees, so
/// `MUTSU_TRIR_INLINE=0` must not be served a chunk compiled with inlining.
// Cost: O(1).
pub fn inline_cache_tag() -> &'static str {
    if inlining_enabled() { "" } else { "+noinline" }
}

impl TrChunk {
    /// Record the file `cf`'s body was declared in, once it is known. A
    /// nested routine is compiled before its enclosing file is stamped
    /// (`CompiledFunction::stamp_source_file`), so this is set from wherever
    /// the stamped function is in hand; an unset file reads as the caller's.
    pub fn note_def_file(&self, cf: &crate::opcode::CompiledFunction) {
        if let Some(file) = cf.source_file_sym() {
            let _ = self.def_file.set(file);
        }
    }
}

/// The package a TRIR body must resolve names in: the routine's own declaring
/// package, exactly as `call_compiled_function_named_inner` establishes it for
/// an untyped call.
///
/// A TRIR frame is not a `RoutineFrame`, so nothing else sets this. Without
/// it, a body declared inside `module C` resolved `CallGen` callees and free
/// variables against whatever package was current at the CALLER — which is
/// `GLOBAL` for `C::call-mm(1)` — and a package-scoped `multi` was then not
/// found at all. A routine-scoped mangled package (`Pkg::&sub/arity`, used for
/// nested subs) is skipped for the same reason the untyped path skips it: it
/// is not a package name.
pub fn trir_body_package(cf: &crate::opcode::CompiledFunction) -> Option<Symbol> {
    let sym = cf.package_sym();
    (!crate::qualified::is_global_package(sym)
        && !cf.package_is_routine_scoped()
        && !cf.code.declared_in_role)
        .then_some(sym)
}

impl TrLink {
    /// Link to `cf`, registered under `key`, when it has a chunk.
    pub fn to(key: Symbol, cf: &crate::opcode::CompiledFunction) -> Option<Self> {
        if let Some(chunk) = &cf.trir {
            chunk.note_def_file(cf);
        }
        Some(TrLink {
            key,
            fingerprint: cf.fingerprint,
            chunk: cf.trir.clone()?,
            pkg: trir_body_package(cf),
        })
    }

    /// Whether the table in hand still agrees with this link. A table that
    /// holds the key under a different body means the routine has been
    /// replaced since it was linked; a table that does not hold the key at
    /// all (a module routine's nested-sub table) has nothing to say, and the
    /// link stands.
    #[inline]
    pub fn current_in(&self, fns: &crate::opcode::CompiledFns) -> bool {
        fns.get(&self.key)
            .is_none_or(|cf| cf.fingerprint == self.fingerprint)
    }
}

/// Where codepoint `v` leaves the tests that follow the copy loop headed at
/// `h`: each is a [`TrOp::JumpCmpLC`] of `slot`, and all jump forward
/// (`trir_compile::peephole_copy_loop::copy_path` checked both), so the walk ends.
// Cost: O(t), t = tests walked.
#[inline]
pub fn copy_run_walk(ops: &[TrOp], h: usize, slot: u16, v: i64) -> usize {
    let mut j = h + 1;
    while let Some(TrOp::JumpCmpLC {
        cmp,
        on,
        slot: s,
        c,
        target,
    }) = ops.get(j)
        && *s == slot
    {
        j = if cmp.eval(v, *c as i64) == *on {
            *target as usize
        } else {
            j + 1
        };
    }
    j
}
