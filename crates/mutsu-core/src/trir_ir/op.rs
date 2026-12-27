//! [`TrOp`]: the TRIR instruction set.

/// The integer comparison of a fused compare-and-branch op: the same test
/// as the stand-alone `EqI` .. `GeI`.
#[derive(Debug, Clone, Copy, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum TrCmp {
    Eq,
    Ne,
    Lt,
    Le,
    Gt,
    Ge,
}

impl TrCmp {
    /// The comparison a stand-alone int compare op makes, if `op` is one.
    pub fn of(op: &TrOp) -> Option<TrCmp> {
        Some(match op {
            TrOp::EqI => TrCmp::Eq,
            TrOp::NeI => TrCmp::Ne,
            TrOp::LtI => TrCmp::Lt,
            TrOp::LeI => TrCmp::Le,
            TrOp::GtI => TrCmp::Gt,
            TrOp::GeI => TrCmp::Ge,
            _ => return None,
        })
    }

    // Cost: O(1).
    #[inline(always)]
    pub fn eval(self, l: i64, r: i64) -> bool {
        match self {
            TrCmp::Eq => l == r,
            TrCmp::Ne => l != r,
            TrCmp::Lt => l < r,
            TrCmp::Le => l <= r,
            TrCmp::Gt => l > r,
            TrCmp::Ge => l >= r,
        }
    }
}

/// One TRIR instruction.
///
/// Operand order is the order the compiler pushed them, per bank: an op
/// reading one operand from each bank pops each bank's top independently, so
/// the two are not interleaved.
#[derive(Debug, Clone, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum TrOp {
    // ---- int bank: literals, slots ----
    /// Push a compile-time integer.
    ConstI(i64),
    /// Push native slot `n`.
    LoadI(u16),
    /// Pop into native slot `n`.
    StoreI(u16),
    /// `slot += 1`, then push the NEW value (Raku's prefix `++`).
    IncI(u16),
    /// `slot -= 1`, then push the new value.
    DecI(u16),
    /// `slot += 1` with the result discarded — the statement-position form.
    IncIVoid(u16),
    /// `slot -= 1`, result discarded.
    DecIVoid(u16),

    // ---- int bank: arithmetic (wrapping, per native `int` semantics) ----
    AddI,
    SubI,
    MulI,
    DivI,
    ModI,
    NegI,
    BitAndI,
    BitOrI,
    BitXorI,
    ShlI,
    ShrI,

    // ---- int bank: comparison, pushing 0/1 ----
    EqI,
    NeI,
    LtI,
    LeI,
    GtI,
    GeI,
    /// Logical negation of an int-bank truth value.
    NotI,

    // ---- num bank (carried in the int bank as bits) ----
    AddN,
    SubN,
    MulN,
    DivN,
    /// `f64` comparison pushing an INT 0/1.
    EqN,
    LtN,
    LeN,
    GtN,
    GeN,
    /// Widen an int-bank integer to a num-bank double.
    IntToNum,
    /// Truncate a num-bank double to an integer.
    NumToInt,
    /// Turn a native integer into a boxed Str for an NQP string operand.
    IntToStr,
    /// Wrap the top of the int bank to a sized native integer (`uint32`,
    /// `int8`, ...), exactly as storing into such a variable does: the low
    /// `bits` bits, sign-extended when `signed`.
    WrapI {
        bits: u8,
        signed: bool,
    },

    // ---- control flow ----
    Jump(u32),
    /// The back edge of an integer loop: [`TrOp::Jump`], counted in
    /// [`super::loop_heat::LoopHeat`]. Only the last pass over a finished
    /// chunk makes one.
    JumpBackCounted(u32),
    /// Pop the int bank; jump when the value is 0.
    JumpIfFalseI(u32),
    /// Pop the int bank; jump when the value is non-zero.
    JumpIfTrueI(u32),
    /// PEEK the int bank; jump when the value is 0, leaving it in place.
    /// `a && b` yields an operand rather than a boolean, so the
    /// short-circuited result is the value already on the bank.
    JumpIfFalseKeepI(u32),
    /// PEEK the int bank; jump when the value is non-zero, leaving it.
    JumpIfTrueKeepI(u32),

    // ---- boxed bank ----
    /// Push constant `TrChunk::constants[i]`.
    ConstObj(u32),
    /// Push boxed slot `n` (clones the `Value`).
    LoadObj(u16),
    /// Pop into boxed slot `n`.
    StoreObj(u16),
    /// Pop a boxed value, push it as a `$` variable holds it: an Array, List
    /// or Hash as one item (`my $l = (1, 2, 3)`), `Any` for `Nil`.
    ItemizeObj,
    /// Pop the int bank, push it boxed.
    BoxI,
    /// Pop the num bank, push it boxed as a `Num`.
    BoxN,
    /// Pop a truth value off the int bank, push it boxed as a `Bool`.
    BoxB,
    /// Pop a boxed value, push a fresh read-only `Scalar` around it: a plain
    /// parameter returned as the routine's value (#17094), the
    /// `OpCode::ReadonlyParamCell` of the bytecode path.
    ReadonlyParamCell,
    /// Pop a boxed value, push its integer. Errors if it is not one — the
    /// checked boundary op of ADR-0110 §3.2.
    UnboxI,
    /// Pop a boxed `nqp::` result being STORED into a native integer
    /// variable, and push its integer — with the assignment's own check, so
    /// a type object dies ("Cannot unbox a type object (Nil) to int.") where
    /// `UnboxI`'s `iarg` coercion reads 0. Operand: the constant holding the
    /// variable's declared type name.
    NarrowStoreI(u32),
    /// Drop the top of the boxed bank.
    PopObj,
    /// Drop the top of the int bank.
    PopI,
    /// Push the cached value of pre-resolved outer lexical `n`
    /// ([`TrChunk::outers`](super::TrChunk::outers)).
    LoadOuter(u16),
    /// Pop a boxed value and assign it to pre-resolved outer lexical `n`
    /// through its shared cell, with the checks the cell's own constraint
    /// makes (`coerce_container_cell_store`), as an untyped `$x = v` on a
    /// captured variable does (ADR-20992 B.3). The frame's copy follows.
    StoreOuter(u16),
    /// Push the value of a dynamic variable (`$*ALLOW-JSONC`), or the
    /// `X::Dynamic::NotFound` Failure when none is declared.
    LoadDynamic(u32),

    // ---- fused, operand-direct forms ----
    //
    // These exist because the generic stack form of the same operation would
    // clone a `Value` (an atomic refcount pair) purely to read through it.
    // `nom-ws`'s loop is entirely these: ADR-0110's measured ~600 ns per
    // iteration is dominated by exactly that kind of traffic.
    /// `nqp::ordat(<boxed slot n>, <int bank>)`: pop a codepoint index, push
    /// the codepoint at it, or -1 past the end. The slot's characters are
    /// materialized once per frame (`TrScratch`'s char memo).
    OrdAtLocal(u16),
    /// `nqp::ordat(<outer n>, <int bank>)`.
    OrdAtOuter(u16),
    /// `nqp::atpos_i(<boxed slot n>, <int bank>)`.
    AtPosILocal(u16),
    /// `nqp::atpos_i(<outer n>, <int bank>)`.
    AtPosIOuter(u16),
    /// `nqp::chars(<boxed slot n>)`, pushing an int.
    CharsLocal(u16),
    /// `nqp::eqat(<boxed slot text>, <constant needle>, <int bank>)`: pop
    /// the position, push 1 when the needle occurs exactly there, else 0
    /// (`compile/nqp_local_str.rs`).
    EqAtLocalC {
        text: u16,
        needle: u32,
    },
    /// `nqp::index(<boxed slot text>, <constant needle>, <int bank>)`: pop
    /// the start, push the index of the next occurrence, or -1.
    IndexLocalC {
        text: u16,
        needle: u32,
    },
    /// `nqp::substr(<boxed slot n>, <int>, <int>)`: pop the length and the
    /// start, push the substring, clamped as [`TrOp::SubstrS`] clamps it.
    SubstrLocal(u16),
    /// `nqp::findcclass` (`want`) / `nqp::findnotcclass` (`!want`) over
    /// boxed slot `text`: pop the count, the offset and the class, push the
    /// index, as [`TrOp::FindCClassS`].
    FindCClassLocal {
        want: bool,
        text: u16,
    },

    // ---- generic (stack-operand) forms of the same reads ----
    /// Pop a boxed string and an int index; push the codepoint, or -1.
    OrdAt,
    /// Pop a boxed list and an int index; push the element as an int.
    AtPosI,
    /// Pop a boxed string; push its length in codepoints.
    CharsS,
    /// Pop an int `$len`, an int `$from` and a boxed string; push the
    /// codepoint substring, clamped exactly as `nqp::substr($s, $from,
    /// $len)`'s own implementation clamps it (negative/past-end `$from`
    /// clamps to the string, a `$len` that runs past the end truncates).
    SubstrS,
    /// Pop an int `$pos`, a boxed needle and a boxed haystack; push 1 when
    /// the needle occurs at exactly codepoint offset `$pos`, else 0 —
    /// `nqp::eqat`'s own answer.
    EqAtS,
    /// `nqp::findcclass` (`want`) / `nqp::findnotcclass` (`!want`): pop the
    /// count, the offset and the class off the native bank and the string off
    /// the boxed one; push the index (`cclass::nqp_find_cclass`).
    FindCClassS {
        want: bool,
    },
    /// `nqp::index($haystack, $needle, $from)`: pop the start off the native
    /// bank and the needle and the haystack off the boxed one; push the
    /// grapheme index, or -1 (`str_prim::nqp_index_value`).
    IndexS,
    /// `nqp::strtocodes($str, $mode, $target)`: pop the target, the mode and
    /// the string; refill the target and push it (`nqp_ops_text::nqp_strtocodes`).
    StrToCodesS,
    /// `nqp::strfromcodes($codes)`: pop the codes, push the string
    /// (`nqp_ops_text::nqp_strfromcodes`).
    StrFromCodesS,
    /// `nqp::p6scalarwithvalue($descriptor, $value)`: pop both, push the
    /// value as an element holds it (`nqp_ops_list::nqp_p6scalarwithvalue`).
    P6ScalarWithValueS,
    /// `nqp::create($type)`: pop the type, push a fresh instance
    /// (`Interpreter::nqp_create`). A core collection or codepoint type is
    /// allocated directly, which observes nothing; any other type first
    /// pushes the deferred routine entries, as the generic op does.
    CreateO,
    /// `nqp::iscclass`: pop the position and the class off the native bank
    /// and the string off the boxed one; push 0/1 (`cclass::nqp_iscclass`).
    IsCClassS,
    /// Pop `n` boxed values and push their concatenation — the lowering of
    /// `"a $b c"`. Runs the interpreter's own `StringConcat`, so a `.Str`
    /// override, a `Proxy` operand and the writeback reconcile behave
    /// identically to the untyped path.
    ConcatN(u16),
    /// Pop two boxed values and push `$a ~ $b`, through the interpreter's own
    /// `Concat` — which is where a user `infix:<~>` override is honoured.
    ConcatBin,
    /// Duplicate the top of the boxed bank.
    DupObj,
    /// Pop a boxed value and push 1 when it is DEFINED — `nqp::ifnull`'s
    /// test, which mutsu answers as "not undefined" because it has no
    /// VM-level null distinct from an undefined Raku value (the untyped
    /// `JumpIfNotNil` arm says the same).
    TruthyDefined,
    /// Pop a boxed value and push 1 when its `.defined` is true: the
    /// `with X { ... }` probe, the VM's `CallDefined` (a Proxy is FETCHed, a
    /// Failure marked handled, a user `.defined` dispatched) through the
    /// same routine (`Interpreter::call_defined_on_stack`).
    CallDefined,
    /// Push a FRESH empty `Hash`. A constant would be shared by every
    /// invocation, and `my %result;` declares a new container each time.
    NewHash,
    /// Push a fresh empty `Array`, for the same reason.
    NewArray,
    /// Push a fresh typed `Array` with its element and native backing metadata.
    NewTypedArray(String),
    /// Pop `n` boxed values and push them as a `List`.
    ///
    /// A comma list in value position. `JSON::Fast`'s `parse-obj` has one:
    /// the parser reads `nqp::stmts(my $d := ..., nqp::stmts(...))` as a
    /// single list-valued argument, and the untyped path builds the list
    /// too — the elements' side effects, not the list, are the point.
    MakeListN(u16),
    /// Pop a boxed value and push its truth as an int-bank 0/1, through the
    /// interpreter's own `eval_truthy` — so a `.Bool` override, a `Failure`
    /// being marked handled, and every other rule behave exactly as they do
    /// under `JumpIfFalse`.
    TruthyObj,

    // ---- `is rw` native parameters (ADR-0110 §3.3's `getlexref_i`) ----
    //
    // The slot holds the ABSOLUTE index of the native slot it aliases, so a
    // write lands in the frame that owns the variable — including when this
    // routine passes the parameter on to another.
    /// Push the value the reference in slot `n` names.
    GetRefI(u16),
    /// Pop and store through the reference in slot `n`.
    SetRefI(u16),
    /// `++` through the reference in slot `n`, pushing the new value.
    IncRefI(u16),
    /// `++` through the reference in slot `n`, result discarded.
    IncRefIVoid(u16),
    /// `--` through the reference in slot `n`, pushing the new value.
    DecRefI(u16),
    /// `--` through the reference in slot `n`, result discarded.
    DecRefIVoid(u16),

    /// Dispatch an `nqp::` op TRIR has no typed form for: pop `arity` boxed
    /// operands, run the ordinary implementation, push the boxed result.
    ///
    /// One opcode covers the whole `nqp::` namespace, which is what makes a
    /// routine written in it compile at all. The typed forms above exist for
    /// the handful that a scanner's inner loop actually executes; everything
    /// else is correct here at the cost of boxing, and boxing is not what the
    /// ~211 ns per opcode was.
    NqpOpGen {
        id: u16,
        arity: u8,
    },
    /// `nqp::getattr` / `getattr_{i,n,s}` whose name operand is a literal
    /// (ADR-0121 D3): pop the class operand and the object, push the
    /// attribute, boxed and converted as the typed read converts it. The name
    /// was resolved when the chunk was compiled; the class operand is
    /// evaluated for its effects and ignored, as the generic op ignores it.
    GetAttrC(
        Box<(
            crate::opcode_sites::NqpAttrName,
            crate::opcode_sites::NqpAttrConv,
        )>,
    ),
    /// Push the value a BAREWORD names — a type object (`Map`, `IB`), a
    /// constant, a package — resolved by name through the ordinary term
    /// resolution, with a type-object answer remembered per registry write
    /// generation (see
    /// [`ClassOperandSite`](crate::opcode_sites::ClassOperandSite)). These
    /// appear as operands of `nqp::getattr`/`istype`/`create`.
    ClassOperand(Box<crate::opcode_sites::ClassOperandSite>),
    /// `nqp::bindattr` / `bindattr_{i,n,s}` whose name operand is a literal:
    /// pop the value, the class operand and the object, bind, and push the
    /// stored value.
    BindAttrC(
        Box<(
            crate::opcode_sites::NqpAttrName,
            crate::opcode_sites::NqpAttrConv,
        )>,
    ),
    /// `nqp::elems` of a boxed operand, answered on the native bank. A list,
    /// an `IterationBuffer` or a `Uni` is counted in place; anything else goes
    /// through the same op the dispatch table runs (ADR-0112 Step 3).
    ElemsO,
    /// `nqp::shift_i` of a boxed operand, answered on the native bank: the
    /// dispatch table's own removal (`Interpreter::nqp_shift_int`), without
    /// its argument vector, name walk and re-boxing. A store into a sized
    /// native (`my uint32 $o = ...`) wraps it as it wraps any native int.
    ShiftIO,
    /// `nqp::push_i(boxed, native)`, through the dispatch table's own body.
    /// Leaves the pushed value boxed, as `NqpOpGen` does.
    PushIO,
    /// `ElemsO` of boxed slot `n`, read in place (ADR-0116 D2.1): the
    /// `LoadObj(n)` + `ElemsO` pair without the clone and its drop.
    ElemsLocal(u16),
    /// `ShiftIO` of boxed slot `n`, in place.
    ShiftILocal(u16),
    /// `PushIO` onto boxed slot `n`: pops only the int.
    PushILocal(u16),
    /// `nqp::istype(x, T)` whose type operand is a bareword
    /// (`ClassOperand`), answered on the native bank (ADR-20992 Part A). Pops
    /// the type operand, then the tested value. When the operand is the
    /// site's type object and the value has a built-in kind, the site's cache
    /// answers it (the bytecode `NqpIsTypeC` site's own
    /// `nqp_istype_site_answer`); anything else runs the dispatch table's op,
    /// as `NqpOpGen` does.
    IsTypeO(Box<crate::nqp_istype_site::NqpIsTypeSite>),
    /// `nqp::isconcrete(x)`, answered on the native bank.
    IsConcreteO,
    /// `nqp::decont(x)`.
    DecontO,
    /// `nqp::atpos(list, i)` with a native index: pops the int, then the
    /// list.
    AtPosO,
    /// `nqp::push_s(target, s)`: leaves the pushed value boxed, as `NqpOpGen`
    /// does.
    PushSO,

    // ---- fused compare-and-branch forms (`peephole.rs`) ----
    //
    // Never emitted by the compiler itself: the peephole pass folds the
    // generic sequence into one of these after the chunk is complete, so
    // every compile rule keeps reasoning about the plain stack forms.
    /// Pop `r`, then `l`; jump to `target` when `cmp(l, r)` equals `on`.
    /// `<cmp>; JumpIf{True,False}I(target)`.
    JumpCmp {
        cmp: TrCmp,
        on: bool,
        target: u32,
    },
    /// Pop `l`; jump to `target` when `cmp(l, c)` equals `on`.
    /// `ConstI(c); <cmp>; JumpIf..I(target)`.
    JumpCmpC {
        cmp: TrCmp,
        on: bool,
        c: i32,
        target: u32,
    },
    /// Jump to `target` when `cmp(<native slot>, c)` equals `on`; touches no
    /// bank. `LoadI(slot); ConstI(c); <cmp>; JumpIf..I(target)`.
    JumpCmpLC {
        cmp: TrCmp,
        on: bool,
        slot: u16,
        c: i32,
        target: u32,
    },
    /// Jump to `target` when the list in boxed slot `slot` is empty.
    /// `ElemsLocal(slot); JumpIfFalseI(target)`.
    JumpIfEmptyLocal {
        slot: u16,
        target: u32,
    },
    /// `PushILocal(n)` whose result is discarded: `PushILocal(n); PopObj`.
    PushILocalVoid(u16),
    /// Jump to `target` when the list in boxed slot `slot` is NOT empty: a
    /// loop's back edge rotated onto its header's test. `Jump(h)` where
    /// `h` is `JumpIfEmptyLocal { slot, target: e }` becomes
    /// `JumpIfNonEmptyLocal { slot, target: h + 1 }; Jump(e)`.
    JumpIfNonEmptyLocal {
        slot: u16,
        target: u32,
    },
    /// Shift an int off the list in boxed slot `list`, wrap it to `bits`
    /// (64 = no wrap) and store it in native slot `slot`; touches no bank.
    /// `ShiftILocal(list); [WrapI { bits, signed };] StoreI(slot)`.
    ShiftIStoreLocal {
        list: u16,
        slot: u16,
        bits: u8,
        signed: bool,
    },
    /// Push native slot `slot` onto the list in boxed slot `list`; touches
    /// no bank. `LoadI(slot); PushILocalVoid(list)`.
    PushISlotLocalVoid {
        list: u16,
        slot: u16,
    },
    /// `nqp::ordat(<boxed slot text>, <native slot pos>)`, pushing the
    /// codepoint: `LoadI(pos); OrdAtLocal(text)`.
    OrdAtLocalSlot {
        text: u16,
        pos: u16,
    },
    /// `nqp::ordat(<boxed slot text>, <the `is rw` reference in native slot
    /// pos_ref>)`: `GetRefI(pos_ref); OrdAtLocal(text)`, the position read of
    /// a scanner that advances a caller's `int $pos is rw` (`nom-ws`).
    OrdAtLocalRef {
        text: u16,
        pos_ref: u16,
    },
    /// Push `nqp::add_i(<native slot slot>, c)`: `LoadI(slot); ConstI(c);
    /// AddI`, or `SubI` with `c` negated. Touches no bank but the push.
    AddLocalIC {
        slot: u16,
        c: i32,
    },
    /// `slot = nqp::add_i(slot, c)`: `AddLocalIC { slot, c }; StoreI(slot)`,
    /// the `$i = $i + 1` of a counting loop; touches no bank.
    AddLocalICVoid {
        slot: u16,
        c: i32,
    },
    /// [`TrOp::AddLocalIC`] through the `is rw` reference in native slot
    /// `pos_ref`: `GetRefI(pos_ref); ConstI(c); AddI`.
    AddRefIC {
        pos_ref: u16,
        c: i32,
    },
    /// [`TrOp::AddLocalICVoid`] through the reference: `AddRefIC { pos_ref,
    /// c }; SetRefI(pos_ref)`, a scanner advancing a caller's `int $pos is
    /// rw` (`$pos = nqp::add_i($pos, 1)`).
    AddRefICVoid {
        pos_ref: u16,
        c: i32,
    },
    /// Pop an index; jump to `target` when the truth of element `index` of
    /// the native int list in free variable `outer` equals `on`:
    /// `AtPosIOuter(outer); JumpIf{True,False}I(target)`, a character-class
    /// table test (`nqp::atpos_i($ws, $ord)`).
    JumpAtPosIOuter {
        outer: u16,
        on: bool,
        target: u32,
    },
    /// Jump to `target` when `cmp(<the codepoint at the reference
    /// pos_ref in boxed slot text>, c)` equals `on`; touches no bank.
    /// `OrdAtLocalRef { text, pos_ref }; JumpCmpC { .. }`.
    JumpCmpOrdAtRefC {
        text: u16,
        pos_ref: u16,
        cmp: TrCmp,
        on: bool,
        c: i32,
        target: u32,
    },
    /// [`TrOp::JumpCmpOrdAtRefC`] at the position in native slot `pos`.
    /// `OrdAtLocalSlot { text, pos }; JumpCmpC { .. }`.
    JumpCmpOrdAtSlotC {
        text: u16,
        pos: u16,
        cmp: TrCmp,
        on: bool,
        c: i32,
        target: u32,
    },
    /// Copy boxed slot `from` into boxed slot `to`; touches no bank.
    /// `LoadObj(from); StoreObj(to)`.
    CopyObjLocal {
        from: u16,
        to: u16,
    },
    /// `UnboxI` of boxed slot `n`, read in place: `LoadObj(n); UnboxI`
    /// without the clone and its drop.
    UnboxILocal(u16),
    /// A whole codepoint copy loop as one op (`peephole_copy_loop.rs`):
    /// [`TrOp::ShiftIStoreLocal`] `{ list, slot, bits, signed }` at this
    /// index, a chain of [`TrOp::JumpCmpLC`] tests of `slot` deciding what
    /// to do with the codepoint, and on the copy path
    /// `push: PushISlotLocalVoid { list: dst, slot }` followed by
    /// `JumpIfNonEmptyLocal { slot: list, target: <this index> }`. The op
    /// runs the loop in place: each codepoint is shifted into `slot` and
    /// walked through the tests; one that reaches `push` is pushed onto
    /// `dst`, and the loop goes on while `list` is not empty, then continues
    /// at `push + 2`. One that leaves the tests anywhere else continues
    /// there with `slot` holding it. The ops it stands for stay in place
    /// behind it, as every other path into them still runs them.
    ShiftCopyRun {
        list: u16,
        slot: u16,
        dst: u16,
        /// Index of the loop's ASCII mask in
        /// [`TrChunk::copy_masks`](super::TrChunk::copy_masks).
        plan: u16,
        bits: u8,
        signed: bool,
        push: u32,
    },
    /// A whole character-class scan as one op (`peephole_copy_loop.rs`):
    /// `OrdAtLocalRef { text, pos_ref }` at this index, then
    /// `JumpAtPosIOuter { outer, on, target: exit }`,
    /// `AddRefICVoid { pos_ref, c }` and `Jump(<this index>)`. The op runs
    /// the loop in place: while the table in free variable `outer` does not
    /// send the codepoint at the reference's position to `exit`, the
    /// position advances by `c`; then it continues at `exit`. `nom-ws`'s
    /// whitespace skip.
    ScanAtPosIRef {
        text: u16,
        pos_ref: u16,
        outer: u16,
        on: bool,
        c: i32,
        exit: u32,
    },
    /// An index-driven codepoint scan as one op (`index_scan.rs`):
    /// `IncI(idx); ElemsLocal(list); JumpCmp { Lt, on: false, target: exit };
    /// LoadI(idx); AtPosILocal(list); StoreI(code)` at this index, then tests
    /// of `code` that lead back here. The op runs the loop in place: while
    /// the advanced index is inside the list and the codepoint read there
    /// walks the tests back to this index (the ASCII answer precomputed in
    /// `TrChunk::copy_masks[plan]`), it goes round again; otherwise it
    /// continues at `exit` or at the first test. JSON::Fast's `str-escape`.
    IndexScanRun {
        idx: u16,
        list: u16,
        code: u16,
        plan: u16,
        exit: u32,
    },

    // ---- inlined callees (ADR-8673 D2, `compile/inline_call.rs`) ----
    /// Enter the inlined body of `chunk.inline_regions[region]`: the guards a
    /// `CallTr` makes (a wrapped or replaced callee bails), the callee's
    /// deferred routine-stack entry, its package and its free variables.
    /// `join` is where the region ends; an error the region turns into a
    /// `Failure` (a `fail` at the callee's boundary) resumes there.
    InlineEnter {
        region: u32,
        join: u32,
    },
    /// The inlined callee returns the value on the boxed bank: leave its
    /// region and continue at `join`.
    InlineReturn {
        region: u32,
        join: u32,
    },
    /// Re-read the inlined callee's free variables after a call it makes, as
    /// its own frame did after each call.
    InlineReseed(u32),
    // ---- calls ----
    /// Call another TRIR routine, resolved at compile time. `site` indexes
    /// [`TrChunk::calls`](super::TrChunk::calls).
    CallTr(u32),
    /// Call a routine TRIR did not resolve — a cold error helper, a routine
    /// in another compunit, anything. The arguments are boxed and handed to
    /// the ordinary dispatch, and the result comes back boxed.
    ///
    /// This is what keeps eligibility from collapsing on cold paths: a
    /// scanner routine whose hot loop is typed usually ends in a `die` helper
    /// that is arbitrary Raku, and refusing the whole routine for it would
    /// leave the hot loop untyped too.
    CallGen(u32),
    /// Call a method on a boxed receiver through the ordinary method
    /// dispatch: pop the arguments and the receiver, push the boxed result.
    /// `site` indexes [`TrChunk::methods`](super::TrChunk::methods). The method-call twin of
    /// `CallGen` (ADR-0112 Step 2).
    MethodGen(u32),

    // ---- `for` with the implicit topic (ADR-20992 B.2, `compile/for_loop.rs`) ----
    /// Pop the iterable and start iterating it: a plain `List` / `Array` or a
    /// lazy list is kept in boxed slot `iter` and read from index `pos` = 0
    /// (native slot); anything else stores its `.iterator` in `iter` and -1
    /// in `pos`. `via_list`: the iterable is the receiver of `.list`
    /// (`for X.list`), called here (`exec_for.rs`).
    ForInit {
        iter: u16,
        pos: u16,
        via_list: bool,
    },
    /// Bind the next element to boxed slot `topic` -- the element's
    /// container when `alias` and the source is an aliasable `Array` -- or
    /// jump to `exit` when there is none.
    ForNext {
        iter: u16,
        pos: u16,
        topic: u16,
        alias: bool,
        exit: u32,
    },

    // ---- closures (ADR-20992 B.6, `compile/closure.rs`) ----
    /// Build a fresh closure from the template
    /// [`TrChunk::closures`](super::TrChunk::closures)`[idx]` and push it on
    /// the boxed bank. Only a closure whose body names no free lexical is
    /// compiled to this op, so the scope it captures is unobservable.
    MakeClosure(u16),
    /// Pop a boxed value and push its zen slice (`$x<>`): the VM's
    /// `DeitemizeZen` through the same routine
    /// (`Interpreter::zen_slice_value`).
    ZenSlice,
    /// Pop two boxed values and push `Bool` of their object identity: `=:=`
    /// between two bare values, the VM's `ContainerEq(0)` through the same
    /// routine (`value::identity::values_same_object`).
    SameObject,

    // ---- exits ----
    /// Return the top of the int bank, boxed.
    ReturnI,
    /// Return the top of the num bank, boxed.
    ReturnN,
    /// Return the top of the boxed bank.
    ReturnObj,
    /// Return `Nil`.
    ReturnNil,
}

impl TrOp {
    /// The jump target this op carries, if it is a jump of any form.
    ///
    /// The one list of jump-bearing ops: a pass that moves or removes ops
    /// rewrites targets through this, so a new jump form cannot be missed.
    pub fn target_mut(&mut self) -> Option<&mut u32> {
        match self {
            TrOp::Jump(t)
            | TrOp::JumpBackCounted(t)
            | TrOp::JumpIfFalseI(t)
            | TrOp::JumpIfTrueI(t)
            | TrOp::JumpIfFalseKeepI(t)
            | TrOp::JumpIfTrueKeepI(t)
            | TrOp::JumpCmp { target: t, .. }
            | TrOp::JumpCmpC { target: t, .. }
            | TrOp::JumpCmpLC { target: t, .. }
            | TrOp::JumpIfEmptyLocal { target: t, .. }
            | TrOp::JumpIfNonEmptyLocal { target: t, .. }
            | TrOp::JumpAtPosIOuter { target: t, .. }
            | TrOp::JumpCmpOrdAtRefC { target: t, .. }
            | TrOp::JumpCmpOrdAtSlotC { target: t, .. }
            | TrOp::ShiftCopyRun { push: t, .. }
            | TrOp::ScanAtPosIRef { exit: t, .. }
            | TrOp::IndexScanRun { exit: t, .. }
            | TrOp::ForNext { exit: t, .. }
            | TrOp::InlineEnter { join: t, .. }
            | TrOp::InlineReturn { join: t, .. } => Some(t),
            _ => None,
        }
    }

    /// Read-only [`TrOp::target_mut`].
    pub fn target(&self) -> Option<u32> {
        match self {
            TrOp::Jump(t)
            | TrOp::JumpBackCounted(t)
            | TrOp::JumpIfFalseI(t)
            | TrOp::JumpIfTrueI(t)
            | TrOp::JumpIfFalseKeepI(t)
            | TrOp::JumpIfTrueKeepI(t)
            | TrOp::JumpCmp { target: t, .. }
            | TrOp::JumpCmpC { target: t, .. }
            | TrOp::JumpCmpLC { target: t, .. }
            | TrOp::JumpIfEmptyLocal { target: t, .. }
            | TrOp::JumpIfNonEmptyLocal { target: t, .. }
            | TrOp::JumpAtPosIOuter { target: t, .. }
            | TrOp::JumpCmpOrdAtRefC { target: t, .. }
            | TrOp::JumpCmpOrdAtSlotC { target: t, .. }
            | TrOp::ShiftCopyRun { push: t, .. }
            | TrOp::ScanAtPosIRef { exit: t, .. }
            | TrOp::IndexScanRun { exit: t, .. }
            | TrOp::ForNext { exit: t, .. }
            | TrOp::InlineEnter { join: t, .. }
            | TrOp::InlineReturn { join: t, .. } => Some(*t),
            _ => None,
        }
    }
}
