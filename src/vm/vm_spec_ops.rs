//! The ops of a compiled body of the specializing tier (`vm_spec_body`,
//! ADR-22739).

use super::vm_method_kernel_value::NumCmp;
use super::vm_operator_values::StrCmp;
use super::vm_spec_body::SpecReturn;
use super::vm_spec_body_loop::SpecLoop;
use super::vm_spec_body_shape::kind_fixes_type_check;
use super::vm_spec_str_cmp::StrFrom;
use crate::symbol::Symbol;
use std::sync::atomic::{AtomicBool, AtomicU32, AtomicU64};

/// The longest body S2 compiles.
pub(super) const MAX_SPEC_OPS: usize = 1024;
/// The deepest value stack a compiled body may need.
pub(super) const MAX_SPEC_STACK: usize = 16;
/// The most `my` scalars a body may declare.
pub(super) const MAX_SPEC_LOCALS: usize = 16;
/// The most attribute stores one body buffers.
pub(super) const MAX_SPEC_STORES: usize = 8;
/// Consecutive bails after which a specialization stops being tried
/// (ADR-22739 D4: a routine that keeps failing a guard runs the interpreter).
pub(super) const MAX_SPEC_BAIL_STREAK: u32 = 8;

/// A compiled body and its bookkeeping.
#[derive(Debug)]
pub(crate) struct SpecBody {
    /// Never used for another body, unlike the address of its code: the key
    /// of its call sites (`vm_spec_call_memo`).
    pub(super) id: u64,
    pub(super) ops: Box<[SOp]>,
    /// The kinds of the positional arguments the body was compiled for
    /// (`spec_profile::observed_kind`).
    pub(super) entry_tuple: Box<[u32]>,
    /// Per accessor op, the accessor lane's `(layout id << 32) | entry` it
    /// last read through, or 0 (`kernel_accessor_read`'s memo).
    pub(super) accessor_slots: Box<[AtomicU64]>,
    /// The body stores attributes.
    pub(super) stores: bool,
    /// The number of `my` scalars the body declares.
    pub(super) locals: u8,
    /// Per `my` scalar, its local slot in the method's code: where a frame
    /// that continues the body (D4) finds it.
    pub(super) local_slots: Box<[u32]>,
    /// Per op, the body op it starts at, then the body's length: where a
    /// frame continues the body when the op cannot run (D4).
    pub(super) src_ip: Box<[u16]>,
    /// The body calls methods: it runs only where a slot frame can continue
    /// it (`spec_resume_frame_ok`).
    pub(super) has_calls: bool,
    /// An op looks a routine or type name up (`ops_ask_names`).
    pub(super) asks_names: bool,
    /// An op reads a variable of the declaring package (`SOp::HashVar`), so
    /// a sub's run needs its routine frame.
    pub(super) reads_package: bool,
    /// What the method's return spec asks of the result.
    pub(super) ret: SpecReturn,
    /// The result kinds (`observed_kind`) the return spec's check passed
    /// for, where the kind alone decides it (`kind_fixes_type_check`), 0
    /// for an empty entry: later results of such a kind skip the check.
    pub(super) ret_kinds: [AtomicU32; 2],
    /// The body's one exit returns `self` (a setter's `...; self`): the
    /// result is the receiver itself and needs no result sharing.
    pub(super) returns_self: bool,
    /// No op makes a call or runs user code (`ops_are_leaf`).
    pub(super) leaf: bool,
    /// Every op is a leaf's or a method call: the body's routine frame can
    /// wait for the first call that is really made (`vm_spec_leaf_call`).
    pub(super) lazy_frame: bool,
    /// Light runs (`vm_spec_leaf_call`) in a row that met a call to really
    /// make: past `MAX_LIGHT_MISSES` the body is no longer run light.
    pub(super) light_misses: AtomicU32,
    /// An accessor op met a receiver whose method of that name is not a
    /// generated accessor (`.get-bounds` on a delegate): the body calls,
    /// and is a leaf no longer. Set once, by the run that found it.
    pub(super) accessor_calls: AtomicBool,
    /// The frame's argument gate (`lean_args_ok`) passed for arguments of the
    /// entry kinds, and every entry kind fixes that answer (see
    /// `SpecBody::kinds_fix_arg_gate`): later calls with the tuple skip it.
    pub(super) args_proved: AtomicBool,
    /// The `&!attr` a `CallAttrCode` site last read, as `at << 48 |
    /// layout id << 16 | (slot + 1)` (0: none): the next read on a receiver
    /// of that layout takes the slot without the by-key search.
    pub(super) attr_code_memo: AtomicU64,
    /// The routine's `&f` parameters, which the body may call.
    pub(super) code_params: super::vm_spec_param_code::CodeParams,
    pub(super) bail_streak: AtomicU32,
    pub(super) disabled: AtomicBool,
    /// Runs counted toward lowering the body to native code, and its native
    /// entry once lowered (`None` inside: it cannot be; ADR-22989 N2).
    #[cfg(feature = "jit")]
    pub(super) native_runs: AtomicU32,
    #[cfg(feature = "jit")]
    pub(super) native: std::sync::OnceLock<Option<usize>>,
    /// The calls inlined into the native code, which holds their addresses.
    #[cfg(feature = "jit")]
    pub(super) inlined: std::sync::OnceLock<Box<[super::vm_spec_native_inline::InlineSite]>>,
    /// The routine-table and lexical-import generations, and the import
    /// chain, under which a `Make` op found `make` to be the built-in
    /// (`spec_make_is_builtin`).
    pub(super) make_gate: [AtomicU64; 3],
    /// The body's `for` loops (`vm_spec_body_loop`).
    pub(super) loops: Box<[SpecLoop]>,
    /// Per type memo (`SOp::TypeCheck`, `SOp::TypeMatch`), the value kind
    /// it last answered for and the answer (`vm_spec_exec_typed`), or 0.
    pub(super) kind_memos: Box<[AtomicU64]>,
    /// Per `MatchNums` op, its `at` and the numbers of its right side.
    pub(super) match_nums: super::vm_spec_body_typed::MatchNumsTable,
    /// The `SetVarTypeScoped` op of each typed `my` (`SpecResume`).
    pub(super) typed_decls: Box<[u16]>,
    /// Bit `k`: the body's `my` `k` is an `@` (an empty Array until stored).
    pub(super) array_locals: u16,
    /// Bit `k`: the body's `my` `k` is a `%` (an empty Hash until stored).
    pub(super) hash_locals: u16,
    /// Per named parameter bound at entry into a `my` of the run
    /// (`vm_spec_body_hash`): the `my`'s index and the parameter's.
    pub(super) seeds: Box<[(u8, u16)]>,
    /// The body is a loop of a running frame (`vm_spec_osr`), whose variables
    /// are its first `my`s, given as the arguments.
    pub(super) running: bool,
    /// Bit `k`: the body stores into the scalar parameter held in its `my`
    /// `k` (`SOp::SeedSet`), so a frame that continues it needs the value.
    pub(super) stored_seeds: u16,
    /// The body's `my @x = @a.map(-> $v { ... })` (`vm_spec_map_decl`).
    pub(super) maps: Box<[super::vm_spec_map_decl::SpecMap]>,
    /// The body's `do given`s (`vm_spec_body_given`).
    pub(super) givens: Box<[super::vm_spec_body_given::SpecGiven]>,
    /// The body's `try` and `do` regions (`vm_spec_try`, `vm_spec_do`).
    pub(super) tries: Box<[super::vm_spec_try::SpecTry]>,
    /// The variables of the declaring routine the body reads (`SOp::Free`).
    pub(super) frees: Box<[super::vm_spec_free::SpecFree]>,
    /// The upvalue indices a method's body reads from the method's capture
    /// (`vm_spec_captures`).
    pub(super) captured: Box<[u16]>,
    /// The generation of the lexical stores those reads were last checked
    /// against (`Interpreter::spec_captures_answer`).
    pub(super) captures_checked: AtomicU64,
    /// The body's `with`/`without` regions (`vm_spec_body_nested`).
    pub(super) topics: Box<[super::vm_spec_body_nested::SpecTopic]>,
}

impl SpecBody {
    /// Whether the body is a leaf (`ops_are_leaf`).
    // Cost: O(1).
    pub(super) fn is_leaf(&self) -> bool {
        self.leaf
            && !self
                .accessor_calls
                .load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Whether the body may run where no call is prepared: a leaf, or a body
    /// whose calls so far were all of such bodies (`vm_spec_leaf_call`).
    // Cost: O(1).
    pub(super) fn light_ready(&self) -> bool {
        self.is_leaf()
            || (self.lazy_frame
                && self.light_misses.load(std::sync::atomic::Ordering::Relaxed)
                    < super::vm_spec_leaf_call::MAX_LIGHT_MISSES)
    }

    /// Whether the body calls methods (`has_calls`, or an accessor op that
    /// turned out to be a call): it runs only where a slot frame can
    /// continue it, and is a frame its callees see.
    // Cost: O(1).
    pub(super) fn calls(&self) -> bool {
        self.has_calls
            || self
                .accessor_calls
                .load(std::sync::atomic::Ordering::Relaxed)
    }

    /// Every entry kind decides the argument gate's answer by itself: a
    /// value of the kind is checked against a parameter's type by its kind
    /// (or, for an instance or type object, its class) alone, with no
    /// contents, wrapper or container to look into. The plan holding the
    /// body is dropped on any type registry write, so the classes stay put.
    // Cost: O(a), a = arguments.
    pub(super) fn kinds_fix_arg_gate(&self) -> bool {
        self.entry_tuple.iter().all(|&k| kind_fixes_type_check(k))
    }
}

/// Where an `AttrIndex` takes its index from.
#[derive(Debug, Clone, Copy)]
pub(super) enum IndexFrom {
    /// The body's `my` scalar.
    Local(u8),
    /// The body's constant.
    Const(u16),
}

/// Where a `KeyUpvalue` takes its key from.
#[derive(Debug, Clone, Copy)]
pub(super) enum KeyFrom {
    /// The body's `my` scalar.
    Local(u8),
    /// The closure's parameter.
    Param(u8),
    /// The body's constant.
    Const(u16),
}

/// The operator of a `Divide`.
#[derive(Debug, Clone, Copy)]
pub(super) enum DivOp {
    Div,
    IntDiv,
    IntMod,
    /// `%`.
    Mod,
    Pow,
    /// `**` of `my int`s, which wraps.
    NativePow,
    /// `%%`, or with `false` `!%%`: a Bool.
    Divisible(bool),
}

/// The identity of the operator of `$x OP= e`, for the operators whose
/// identity is a number that needs no allocation.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum StepSeed {
    Zero,
    One,
    NegativeInfinity,
    PositiveInfinity,
}

impl StepSeed {
    // Cost: O(1).
    pub(super) fn of(identity: crate::token_kind::MetaAssignIdentity) -> Option<Self> {
        use crate::token_kind::MetaAssignIdentity as Id;
        match identity {
            Id::Zero => Some(Self::Zero),
            Id::One => Some(Self::One),
            Id::NegativeInfinity => Some(Self::NegativeInfinity),
            Id::PositiveInfinity => Some(Self::PositiveInfinity),
            _ => None,
        }
    }

    // Cost: O(1).
    pub(super) fn value(self) -> crate::value::Value {
        use crate::value::Value;
        match self {
            Self::Zero => Value::int(0),
            Self::One => Value::int(1),
            Self::NegativeInfinity => Value::num(f64::NEG_INFINITY),
            Self::PositiveInfinity => Value::num(f64::INFINITY),
        }
    }
}

/// How `SOp::OwnElemStep` and `SOp::AttrElemStep` step an element.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) struct ElemStep {
    /// The container is a Hash, else an Array.
    pub(super) hash: bool,
    pub(super) up: bool,
    /// The expression's value is the old one.
    pub(super) post: bool,
}

/// One op of a compiled body, over a value stack.
#[derive(Debug, Clone, Copy)]
pub(super) enum SOp {
    /// Push the body's constant at this index.
    Const(u32),
    /// Push `Nil`.
    Nil,
    /// Push `True` / `False`.
    Bool(bool),
    /// Push the positional argument at this index (the invocant not counted).
    Param(u16),
    /// `Param`, in the read-only Scalar a routine returns its parameter in
    /// (`ReadonlyParamLocal`).
    ParamCell(u16),
    /// Push the plain scalar named parameter at this index of the
    /// signature: the last argument Pair with its key, else its constant
    /// default (`vm_spec_exec_named.rs`).
    Named(u16),
    /// Push the receiver.
    SelfValue,
    /// Captured variable `i` of the closure being run (`SpecRun::upvalues`),
    /// of whatever kind it holds.
    Upvalue(u16),
    /// Variable `i` of `SpecBody::frees`: one of the routine that declares
    /// this nested sub (`vm_spec_free`).
    Free(u16),
    /// Push the receiver's scalar attribute behind local slot `idx`: the
    /// buffered store when the body stored it, else the attribute cell's
    /// value through the body's attribute-site cache.
    Attr(u32),
    /// The generated accessor `name` of the top value, through the accessor
    /// lane; the second field indexes the body's accessor memo. A pure read.
    /// In a body that makes calls, a value whose `name` is no generated
    /// accessor takes the method call of body op `at` (the third field).
    Accessor(Symbol, u16, u16),
    /// Bail unless the top value can never be an array's share source (the
    /// body's `MarkArrayShareSource`, a no-op for such a value).
    NoArrayShare,
    /// Pop the top value as the new value of the receiver's private scalar
    /// attribute behind local slot `idx` (buffered).
    AttrStore(u32),
    /// `$!a++`, `$!a--`, `++$!a` or `--$!a` on the receiver's private scalar
    /// attribute behind local slot `slot`, a plain `Int`: the store of the
    /// next value (buffered as `AttrStore`'s), and a push of it or, for a
    /// postfix (`post`), of the value before.
    AttrStep { slot: u32, up: bool, post: bool },
    /// The first half of `$!a OP= e`: the attribute behind local slot `.0`,
    /// or while it is undefined the operator's identity.
    AttrMeta(u32, StepSeed),
    /// `$s ~= e` on the body's `my` `k`; with `seed`, an undefined one starts
    /// as the empty string.
    ConcatLocal { k: u8, seed: bool },
    /// `min` (`true`) or `max` of two plain numbers.
    MinMax(bool),
    /// `"$a-$b"`: the string of the top `n` values.
    Join(u8),
    /// Push the body's `my` scalar `k` (`Any` until it is stored).
    LocalGet(u8),
    /// Pop a value into the body's `my` scalar `k`.
    LocalSet(u8),
    /// Replace the top value by what its container holds.
    Decont,
    /// [`Self::Decont`], but a plain parameter's read-only `Scalar` stays
    /// (`OpCode::DerefResult`).
    DecontResult,
    /// `+`, `-` or `*` on two plain numbers (`b'+'`, `b'-'`, `b'*'`).
    Arith(u8),
    /// `/`, `div`, `mod`, `%`, `**` or `%%` on two plain numbers
    /// (`vm_spec_exec_arith`).
    Divide(DivOp),
    /// `-` before a plain number.
    Negate,
    /// A numeric comparison of two plain numbers.
    NumCmp(NumCmp),
    /// `cmp`, `<=>` or `leg` of two plain values (`vm_spec_order`).
    Order(super::vm_spec_order::OrderOp),
    /// `eq`, `ne`, `lt`, `gt`, `le` or `ge` of two plain strings.
    StrCmp(StrCmp),
    /// The same on operands read in place (`vm_spec_str_cmp`).
    StrCmpRead {
        cmp: StrCmp,
        left: StrFrom,
        right: StrFrom,
    },
    /// Prefix `!` / `not`.
    Not,
    /// `?v` / `so v`: the top value's truth.
    Truthy,
    /// Push a copy of the top value.
    Dup,
    /// Drop the top value.
    Pop,
    /// Pop the top value; continue at op `t` when it is false.
    JumpIfFalse(u16),
    /// Continue at op `t` when the top value is true, keeping it.
    JumpIfTrue(u16),
    /// Continue at op `t` when the top value is defined, keeping it (`//`).
    JumpIfDefined(u16),
    /// Continue at op `t`.
    Jump(u16),
    /// `$x++` (`true`) or `$x--` as a statement on the body's `my` `k`.
    LocalStep(u8, bool),
    /// `my ($a, $b) = LIST`: the list on top of the stack, into the first `n`
    /// locals of `to`.
    Destructure { n: u8, to: [u8; 4] },
    /// `%h.item` or `@a.item` of the container on top of the stack.
    ItemOf,
    /// `[$a, $b]`: an Array of the top `n` values.
    RealArray(u8),
    /// `($a, $b)`: a List of the top `n` values.
    CommaList(u8),
    /// The top value, read from the body's `my` `k` of type constant `tc`
    /// (`u32::MAX`: untyped), in a container of its own
    /// (`vm_spec_body_nested::handed_out_variable`).
    VarCell { k: u8, tc: u32 },
    /// The container of the `$` attribute at local slot `.0`, in place of its
    /// value on top of the stack (`vm_spec_attr_cell`).
    AttrCell(u32),
    /// `@out.push(v)` on the declaring routine's array, which is below the
    /// value and stays: body op `at` is the call.
    FreePush(u16),
    /// `%memo{$k} = v` (key, value on the stack) on variable `i` of
    /// `SpecBody::frees`, leaving the value.
    FreeHashStore(u16),
    /// Return the top value.
    Ret,
    /// The method call of body op `at` (a `CallMethod`/`CallMethodMut`
    /// with `arity` positional arguments under the receiver) through its
    /// site's call plan: an effect (ADR-22739 S3).
    Call { at: u16, arity: u8, method: Symbol },
    /// `ContainerizePair` before a positional argument: a no-op for any
    /// value but a `Pair`, which stops the run.
    PosArg,
    /// `$o.acc{$k} = v` (`__mutsu_index_assign_method_lvalue`, five
    /// arguments): the store into a public `%` attribute's Hash through its
    /// generated accessor, by `try_accessor_hash_elem_store_lane`; with
    /// `positional`, `$o.acc[$i] = v` into an `@` attribute's Array, by
    /// `try_accessor_array_elem_store_lane`. Body op `at` is the call.
    AccessorElemStore { at: u16, positional: bool },
    /// The target variable of `$v.acc{$k} = e` (`WrapVarRef`, whose VarRef
    /// only an element store through an accessor consumes): kept as its
    /// value, a plain object; anything else leaves the op to the frame.
    VarTarget,
    /// `%h{$k}:p` (`:k`, `:v`, `:kv`) on a Hash (`__mutsu_subscript_adverb`,
    /// five arguments, a constant read-only adverb; `lexchain`: a sixth, the
    /// lexical-import chain marker of a scope with `use`s): the builtin's own
    /// read. `sourced`: the call names its arguments, which a warning about the
    /// key reads, so only a plain `Str` key is answered here.
    SubscriptAdverb { lexchain: bool, sourced: bool },
    /// `MarkAccessorRefContext` with the generated accessor call after it
    /// (`$o.children.push: ...`): the accessor's value, which must be the
    /// attribute's Hash or Array itself (no container promotion applies).
    /// The call is body op `at` (the third field).
    AggAccessor(Symbol, u16, u16),
    /// `$h{$k}` passed to a method (`IndexArgRef`, body op `at`): the
    /// element's value, as the frame reads it for a method that does not bind
    /// that argument to its caller's container.
    IndexArgKey(u16),
    /// A statement's value is sunk (`SinkPop*`): a plain value or an object
    /// whose class declares no `sink` and that is not a `Failure`.
    Sink,
    /// `ReadonlyParamCellTyped` of the type named by this constant: a no-op
    /// while the type does not itemize its parameters, else a failure.
    RoCell(u32),
    /// `MarkRwArgRefContextCallee` (at body op `at`) of a method callee: a
    /// no-op while no candidate of the callee's name in its invocant's MRO
    /// binds this positional to the caller's container.
    NoRwBind(u16),
    /// `ResolveAttrRwCandidate`: a no-op while no container was requested
    /// for the argument (the frame then leaves the plain value in place).
    NoAttrRw,
    /// Pop the value of a variable a list declaration assigned: a `Slip` in it
    /// is a failure, as it spreads over the targets (`OpCode::IsSlip`).
    NoSlip,
    /// The bare word of this constant, as the site's type-object memo
    /// answers it here; a failure on a miss.
    BareWord(u32),
    /// Push the `%` variable of the name constant, one of the package block
    /// that declares the running sub (`spec_hash_var`).
    HashVar(u32),
    /// `.defined` of the top value, for a value whose answer is fixed by its
    /// kind (a code object, a plain value, `Nil`, a core type object).
    Defined,
    /// `CallOnValue` at body op `at`: call the value under `arity` bare
    /// arguments with them (an effect).
    CallValue { at: u16, arity: u8 },
    /// `CallFunc` at body op `at` with `arity` positional arguments: the
    /// routine the name's light-call cache holds (an effect).
    /// `marked`: the op starts at the `WrapVarRef` before the call, as
    /// `ValueArg` would, and the callee has to bind the value.
    CallSub { at: u16, arity: u8, marked: bool },
    /// The same under a `use`, for the `LexImportCall` at body op `at` and the
    /// `CallFunc` after it (`vm_spec_sub_import`).
    CallImport { at: u16, arity: u8 },
    /// The same for a built-in numeric function (`pure_builtin`) of plain
    /// numbers, which no routine of the program hides.
    CallPure { at: u16, arity: u8 },
    /// `WrapVarRef` of an argument of the `CallFunc` at body op `at`: its
    /// callee binds the value, so the value goes as it is.
    ValueArg(u16),
    /// `WhileLoop`: the loop runs from here.
    WhileStart(u8),
    /// The end of the condition of loop `l`: pop it, and leave the loop when
    /// it is false.
    WhileTest(u8),
    /// `Class.new(k => v, ...)` at body op `at`, every one of its `arity`
    /// arguments named, through the construction lanes (an effect).
    New { at: u16, arity: u8 },
    /// `$<key>` (the constant `<key>`) on the body's `$/` parameter: the
    /// match's named capture, as `GetCaptureVar` reads it.
    Capture(u32),
    /// `.made` of the top value, a `Match` whose class adds no `made`.
    Made,
    /// `make` of the top value at body op `at`: the `$/` parameter's
    /// `.made` (an effect).
    /// `make`; `chain` is the lexical-import chain its call site checks
    /// first (`LexImportCall`), or `u32::MAX`.
    Make { at: u16, chain: u32 },
    /// `$/.values[k]` of the Match on top of the stack.
    MatchValue(u16),
    /// `@!a[i]`: `Attr(attr)`, the push of `from` and `Index` in one, reading
    /// the element out of the attribute's own array (`spec_attr_index`), then
    /// on past the two ops it stands for, which stay behind it. When it
    /// cannot, it is `Attr(attr)` and those two run.
    AttrIndex { attr: u32, from: IndexFrom },
    /// `@a[$i]`: an `Int` element read of a plain `List`/`Array`.
    Index,
    /// `%h{$k}`: an element read of a plain Hash that holds the key.
    IndexKey,
    /// `%h{$k}:exists` (`:!exists` when negated) of a plain Hash.
    ExistsKey(bool),
    /// `&!f(args)`: the private code attribute of `self`, or `f(args)` of a
    /// `&f` parameter (`vm_spec_param_code`), called with the
    /// `arity` arguments on top of the stack (the `CallOnCodeVar` at `at`).
    CallAttrCode { at: u16, arity: u8 },
    /// `&f` as a value: the code object of the `&f` parameter at this index
    /// (`vm_spec_param_code`).
    CodeParam(u16),
    /// Before `|@args` of the `CallAttrCode` at body op `at`: a failure when
    /// that callee binds the elements' containers (`vm_spec_slip_call`).
    SlipCallee(u16),
    /// `MarkRwArgRefContextCallee` (body op `mark`) of an argument of the
    /// `CallAttrCode` at body op `call`: a failure when that callee binds the
    /// argument to the caller's container (`vm_spec_slip_call`).
    AttrCodeArg { mark: u16, call: u16 },
    /// `|@args`: the top Array as the Slip of its elements.
    SlipArg,
    /// `^$n`, `$a .. $b` or `$a ..^ $b` of plain `Int`s, as a value.
    IntRange { upto: bool, excl: bool },
    /// `ClearElementSource`: a `with` whose condition is false forgets the
    /// element it read.
    ClearSource,
    /// An op with nothing to do in a compiled body.
    Nop,
    /// The `try` or `do` region `t` of the body, up to the op after it
    /// (`vm_spec_try`).
    Try(u8),
    /// The top value, unless it is a Failure, which body op `at` throws: an
    /// unhandled one, or with `any` every one (`ThrowIfFailure`,
    /// `FatalizeCallResult`).
    Fatalize { at: u16, any: bool },
    /// `for ^$n -> $i {`: loop `l` takes the range's end; an empty range
    /// jumps to `end` (`vm_spec_body_loop`).
    ForStart { l: u8, end: u16, takes: u8 },
    /// The end of loop `l`'s body: the next iteration from op `body`, or on.
    ForNext { l: u8, body: u16 },
    /// `last` in loop `l`: on past its `ForNext`.
    ForLast(u8),
    /// `my T $x = e`'s check of the top value against the constraint of
    /// constant `tc`; `memo` indexes the body's type memos
    /// (`vm_spec_body_typed`).
    TypeCheck { tc: u32, memo: u16 },
    /// The `SmartMatchExpr` at body op `at` whose right side is a bare type
    /// name: the top value's type test (`vm_spec_exec_typed`).
    TypeMatch { at: u16, negate: bool, memo: u16 },
    /// `.elems` of the receiver's `@`/`%` attribute behind local slot `idx`.
    AttrElems(u32),
    /// `.abs` (0) or `.isNaN` (1) of the top value, an `Int` or a `Num`.
    NumMethod(u8),
    /// `$x OP= e`'s read of the body's `my` scalar `k`, seeded with the
    /// operator's identity while undefined.
    LocalMeta(u8, StepSeed),
    /// An op the tier does not compile, on a branch: the frame runs it.
    Deopt,
    /// `@!a.push(v)` of the top value, sunk (an effect).
    AttrPush(u32),
    /// `@!a.push(v)` whose value is used (a method's last statement): the
    /// push, leaving the Array on the stack (an effect).
    AttrPushValue(u32),
    /// `@!a.pop`, or `@!a.shift` (`true`), of the Array on top (an effect).
    AttrTake(u32, bool),
    /// `@!a = []` (an effect).
    AttrClear(u32),
    /// `%!h = %p` of the top value into the receiver's `%` attribute that
    /// body constant `k` names (an effect).
    AttrHashAssign(u32),
    /// `@!a = e` of the top value into the receiver's `@` attribute that body
    /// constant `k` names (an effect; reifying a Seq runs its code).
    AttrArrayAssign(u32),
    /// `my @x = e` into the body's `my` `k`: a fresh Array of the top value.
    ArrayDecl { k: u8, at: u16 },
    /// `@x = e` of the top value into the body's `my @x` `k`, whose Array is
    /// refilled in place. `keep`: as an expression, the Array is its value.
    ArrayRefill { k: u8, at: u16, keep: bool },
    /// `my @x = e.map(-> $v { ... })` or `e.kv.map(-> $k, $v { ... })`, entry
    /// `m` of `SpecBody::maps`: the block's own compiled body run per element
    /// of the top value, without making the block (`vm_spec_map_decl`).
    MapDecl { m: u8 },
    /// `@a[0, 1]`, `@a[1 .. *]` whose elements the next op reads
    /// (`vm_spec_slice`); `recv` as `IndexRecv`.
    Slice { recv: bool },
    /// `e.map({ ... }).sum` and the like: entry `m`, folded into a value.
    MapValue { m: u8 },
    /// `%h<k>` / `%h{$k}` on captured variable `i` of the closure being run
    /// (`KeyUpvalueAt`).
    KeyUpvalue { i: u16, key: KeyFrom },
    /// `@a[e]` (`positional`) or `%h{e}` of the top value on captured
    /// variable `i` of the closure being run (`IndexUpvalue`, `KeyUpvalue`).
    IndexUpvalue { i: u16, positional: bool },
    /// Drop the value below the top one: a `given`'s topic, once a clause
    /// has left its value (`vm_spec_body_given`).
    Nip,
    /// Pop the top value into the place of the `n`th below it, unless a
    /// container is there (`OpCode::ReplaceBelow`).
    ReplaceBelow(u8),
    /// Replace the entry `n` below the top by the value its container holds
    /// (`OpCode::DecontBelow`).
    DecontBelow(u8),
    /// The `SmartMatchExpr` at body op `at` whose right side is numeric
    /// constants joined by `|` (`const_num_rhs`): a numeric test of the top
    /// value.
    MatchNums { at: u16, negate: bool },
    /// The `SmartMatchExpr` at body op `at` whose right side is a regex
    /// literal, in a routine that never reads its `$/` and asks the result
    /// only for its truth (`vm_spec_match_truth`).
    MatchTruth { at: u16, negate: bool },
    /// Such a match in a routine that reads the Match, which goes to local
    /// `k` (`vm_spec_match_truth::match_local`).
    MatchKeep {
        at: u16,
        k: u8,
        gives: super::vm_spec_match_truth::MatchGives,
    },
    /// `$0`, `$1`: positional capture `.1` of the Match in local `.0`.
    MatchCapture(u8, u16),
    /// `$<x>`: the capture named by constant `.1` of the Match in local `.0`.
    MatchNamed(u8, u16),
    /// `~x`.
    StrOf,
    /// `+x`.
    NumOf,
    /// `when 1` / `when 'a'` of a `given` ladder: whether the topic, `my`
    /// `.0`, matches the literal, constant `.1` (`vm_spec_body_ladder`).
    LitMatch(u8, u16),
    /// `Decont`: strip one `Scalar` from the top value.
    Unscalar,
    /// `key => v` as a named argument (`MakeNamedArg`, neither readonly nor
    /// lazy) of a value that is no variable reference: the named Pair
    /// (`vm_spec_exec_make`).
    NamedPair,
    /// `%(k => v, ...)` of `n` keys (`MakeHash`) whose keys are no type
    /// objects and whose values are no Proxy: the Hash (`make_hash_of_kv`).
    MakeHash(u16),
    /// `@a[*-k]` (`upto` false: the element) or `@a[^(*-k)]` (`upto`: the
    /// List of the elements before it) of a plain eager Array, as the
    /// subscript reads the WhateverCode's answer (`MakeLambda`, maybe a
    /// `LexImportBuiltinOp`, then the subscript op).
    /// `at` is the `MakeLambda`.
    FromEnd { k: u16, upto: bool, at: u16 },
    /// `LexImportBuiltinOp` of constant `name` under import chain `chain`:
    /// nothing while it binds no operator (`spec_no_op_import`), else a
    /// failure.
    NoOpImport { chain: u32, name: u32 },
    /// `k => $v` (`WrapVarRef` of the body's `my` just read, maybe a
    /// `LexImportInfix` of constant `name` under import chain `chain`, else
    /// `u32::MAX`, then `MakePair`) that a hash declaration or a `push`
    /// copies: the Pair of the key and the value.
    PairOf { chain: u32, name: u32 },
    /// `my %h = e` into the body's `my` `k`: a fresh Hash of the Pairs on
    /// top of the stack.
    HashDecl(u8),
    /// `.values` of a declared `%`, or `.flat(:hammer)` / `.any` of it, at
    /// body op `at` (`vm_spec_body_hash`).
    ValuesChain { at: u16, arity: u8 },
    /// Pop a value that is no container into the `with` condition's temp `k`,
    /// as it is.
    TempSet(u8),
    /// `k => v` in the list a `my %h` is declared from: the Pair (`chain` and
    /// `name` as `PairOf`'s).
    ListPair { chain: u32, name: u32 },
    /// `my %h = k => v, ...` of the `n` Pairs on top of the stack into the
    /// body's `my` `k`.
    HashDeclList { k: u8, n: u8 },
    /// `@a[$i].m` / `%h{$k}.m`'s receiver (`IndexInvocantRef`): the element's
    /// value, while no method takes its invocant raw. The field: `[ ]`.
    IndexRecv(bool),
    /// `Itemize`: the value as one item.
    Itemize,
    /// The type a bare word of constant `name` names behind import chain
    /// `chain` (`LexImportCall`, `GetBareWord`): the site's remembered type.
    ImportWord { chain: u32, name: u32 },
    /// `$p = e` on an `is copy` scalar parameter `param`, which the run holds
    /// in its `my` `k`: a value its type admits, but not `Nil` (the store
    /// would reset it).
    SeedSet { k: u8, param: u16 },
    /// `@x = |e` (`MakeListSlip`, `CheckReadOnly`, `SetLocal`) on the run's own
    /// `@` `k`: a plain Array's elements, refilled in place.
    SlipRefill(u8),
    /// `a ~ b` of plain strings and numbers, or a `.WHICH`.
    Concat,
    /// The operand of `OP=` on top of the stack, or while it is undefined the
    /// operator's identity.
    MetaSeed(StepSeed),
    /// `@x.push(v)` into the body's own `my @x` `k`; `keep` leaves the Array.
    OwnPush { k: u8, keep: bool },
    /// `@x[$i] = v` (index, value) into the body's own `my @x` `k`.
    OwnElemStore(u8),
    /// `v xx $n` of a plain scalar and an `Int` count: a Seq, or a List when
    /// all its use is to be `stored` into an Array.
    ListRepeat { stored: bool },
    /// `e>>.name` for a pure method of plain scalars, by its name constant
    /// (`vm_spec_hyper`).
    HyperScalar(u32),
    /// `e>>.WHICH.join(c)`, by the constant's index: the text alone, without
    /// the identities it is made of (`vm_spec_hyper`).
    WhichJoin(u32),
    /// `|e` as the whole right side of a `my @x =`: the elements of `e`.
    SlipList,
    /// `[op] |e` (`slip`) or `[op] e` for the built-in `+` or `*`
    /// (`vm_spec_reduce`); `import` is the body op that asks whether an import
    /// binds the operator.
    Reduce {
        op: u8,
        import: Option<u16>,
        slip: bool,
    },
    /// `@a[$i]` passed to the code value this many arguments below it.
    IndexArgCode(u8),
    /// `RwArgCalleeBindsContainer` of the code value this many arguments below
    /// (`$f(%h<a>[$i])`): pushes `False`, for a callee that takes plain values.
    CodeArgPlain(u8),
    /// `C[T].new` of the `len` body ops from `at` (`vm_spec_carray`).
    CArrayNew { at: u16, len: u8 },
    /// The type object the sigilless term of name constant `.0` holds
    /// (an imported `CArray`).
    TermType(u32),
    /// The core keyword (`True`, `Nil`) at a body op of a unit whose imports
    /// may install another under that name (`GetShadowableTerm`): its
    /// constant, as long as no import did.
    KeywordTerm(u16),
    /// `CArray[$type].new` (the class, the element type).
    CArrayNewOf,
    /// `$array[$i] = v` (index, value) into the typed `CArray` the body's
    /// `my` `k` holds (an effect).
    CArrayStore(u8),
    /// `.list` of a loop's source: the plain List or Array itself.
    PlainList,
    /// `%h{key} = v` (key, value) into the body's own `%` `k`.
    HashStore(u8),
    /// `%h{key}[$i] = v` (value, index, key) into the Array an entry of the
    /// body's own `%` `k` holds (an effect).
    HashRowStore(u8),
    /// `root[a][b] = v` (value, `b`, `a`) into the row at `a` of an own
    /// variable or of an attribute, an Array or (`positional` false) a Hash
    /// at each step (an effect, `vm_spec_nested_store`).
    ChainStore {
        root: super::vm_spec_nested_store::ChainRoot,
        row_positional: bool,
        elem_positional: bool,
    },
    /// `@!a[$i] = v` (index, value) into an existing element of the
    /// receiver's `@` attribute behind local slot `idx` (an effect).
    AttrElemStore(u32),
    /// `%!h{key} = v` into the receiver's `%` attribute behind local slot
    /// `idx`: key and value become the stored value (an effect).
    AttrHashStore(u32),
    /// `$_`: the value in the container that the `my` `k` holds
    /// (`SpecLoop::cell`).
    TopicCell(u8),
    /// `%h{key}++` and the like on the body's own container `k`: the key
    /// becomes the old or new value (`vm_spec_elem_step`).
    OwnElemStep { k: u8, how: ElemStep },
    /// The same on the receiver's aggregate attribute behind local slot
    /// `slot` (an effect).
    AttrElemStep { slot: u32, how: ElemStep },
    /// `%h{key}:delete` on the body's own hash `k`: the key becomes the
    /// removed value.
    OwnDelete(u8),
    /// The same on the receiver's `%` attribute behind this local slot (an
    /// effect).
    AttrDelete(u32),
    /// `SOp::IndexRecv(true)` of a subscript that may be a slice
    /// (`@!a[0..1]`): then the List of the elements' containers.
    IndexCells,
    /// `x (elem) @list` (`vm_spec_scan_ops`).
    ElemOf,
    /// `$list[$i]` of an immutable List, the element as it is stored
    /// (`vm_spec_list_elem`, with the next three).
    ListElem,
    /// `|$list[from ..^ to]` of an immutable List: a Slip of those elements.
    SpanSlip { from: u16, to: u16 },
    /// The code value under the Slip on top, called with its elements.
    CallSpread(u16),
    /// The value of the `BEGIN` at this body op, which has run.
    BeginValue(u16),
}
