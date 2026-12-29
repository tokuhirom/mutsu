//! ADR-0097 slice 1: a binding's own metadata, addressed by its compile-time
//! local slot, instead of thirteen name-derived vectors on `CompiledCode`.
//!
//! Before this, `CompiledCode` carried five separate `Vec<Symbol>` — one per
//! `__mutsu_*` env-key namespace a scalar store or declaration probes on
//! every access — plus two `Vec<bool>` bitmaps (`plain_locals`,
//! `simple_scalar_locals`) answering questions later campaigns found they
//! needed about the same slot. Each was added by a different perf campaign,
//! each indexed by the same local slot number, and none of them referenced
//! each other. This module folds all seven into one `Vec<BindingDesc>`, one
//! entry per local slot, so the next property a campaign needs is a field on
//! an existing struct rather than a fourteenth parallel vector.
//!
//! This slice is a pure consolidation: no `__mutsu_*` namespace is retired
//! and no probe changes shape. [`crate::opcode::CompiledCode::alias_sym`] and
//! its four siblings, and the `is_plain_local`/`simple_scalar_local_desc` predicates,
//! keep their exact prior fallback behaviour for a hand-built chunk whose
//! `locals` outgrew its descriptors (see each accessor's own doc comment).
//! Later ADR-0097 slices grow [`BindingDesc`] with the declaration-settled
//! and binding-shape properties currently still living under their own
//! `__mutsu_*` `Env` keys, retiring one `MetaNs` namespace per field added.

use crate::symbol::Symbol;

/// Bitmap of the two per-slot facts that are settled by a scan of the slot's
/// *name* alone, and therefore fixed at `Compiler::alloc_fresh_local` time for
/// the life of the slot.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct BindingFlags(u16);

impl BindingFlags {
    /// See [`BindingFlags::plain_local`].
    const PLAIN_LOCAL: u16 = 0b01;
    /// See [`BindingFlags::simple_scalar_local`].
    const SIMPLE_SCALAR_LOCAL: u16 = 0b10;
    /// See [`BindingFlags::readonly_term`].
    const READONLY_TERM: u16 = 0b100;
    /// See [`BindingFlags::readonly_term`].
    const OTHER_TERM_DECL: u16 = 0b1000;
    /// See [`BindingFlags::bound_expr_term`].
    const BOUND_EXPR_TERM: u16 = 0b1_0000;
    /// See [`BindingFlags::readonly_loop_param`].
    const READONLY_LOOP_PARAM: u16 = 0b10_0000;
    /// See [`BindingFlags::named_by_stashed_body`].
    const NAMED_BY_STASHED_BODY: u16 = 0b100_0000;
    /// See [`BindingFlags::simple_array_local`].
    const SIMPLE_ARRAY_LOCAL: u16 = 0b1000_0000;
    /// See [`BindingFlags::simple_hash_local`].
    const SIMPLE_HASH_LOCAL: u16 = 0b1_0000_0000;
    /// See [`BindingFlags::marked_readonly`].
    const MARKED_READONLY: u16 = 0b10_0000_0000;
    /// See [`BindingFlags::typed_readonly_param`].
    const TYPED_READONLY_PARAM: u16 = 0b100_0000_0000;
    /// See [`BindingFlags::block_scoped`].
    const BLOCK_SCOPED: u16 = 0b1000_0000_0000;

    #[inline]
    pub fn new(plain_local: bool, simple_scalar_local: bool) -> Self {
        let mut bits = 0;
        if plain_local {
            bits |= Self::PLAIN_LOCAL;
        }
        if simple_scalar_local {
            bits |= Self::SIMPLE_SCALAR_LOCAL;
        }
        BindingFlags(bits)
    }

    /// Whether every declaration of the slot's variable stands in a block
    /// inside the chunk's body (`{ my $x }`, compiled inline): only code of
    /// that block sees it (`StaticCodeInfo::outer_block_names`).
    #[inline]
    pub fn block_scoped(self) -> bool {
        self.0 & Self::BLOCK_SCOPED != 0
    }

    /// Record where a declaration of the slot's variable stands: `new` for
    /// the first one, `in_block` for one inside an inline block.
    #[inline]
    pub fn note_declaration_scope(&mut self, new: bool, in_block: bool) {
        if !in_block {
            self.0 &= !Self::BLOCK_SCOPED;
        } else if new {
            self.0 |= Self::BLOCK_SCOPED;
        }
    }

    /// Mark the slot as a plain `@` lexical (see [`Self::simple_array_local`]).
    #[inline]
    pub fn note_simple_array_local(&mut self) {
        self.0 |= Self::SIMPLE_ARRAY_LOCAL;
    }

    /// True if the slot's name is a plain `@` lexical: `@` followed by a name
    /// `Compiler::is_simple_scalar_store_name` admits (no twigil, qualifier,
    /// anonymous-container marker or term symbol). The `my @x = <list>`
    /// declaration lane (`vm_decl_array_lane.rs`) serves only such a slot.
    #[inline]
    pub fn simple_array_local(self) -> bool {
        self.0 & Self::SIMPLE_ARRAY_LOCAL != 0
    }

    /// Mark the slot as a plain `%` lexical (see [`Self::simple_hash_local`]).
    #[inline]
    pub fn note_simple_hash_local(&mut self) {
        self.0 |= Self::SIMPLE_HASH_LOCAL;
    }

    /// True if the slot's name is a plain `%` lexical, as
    /// [`Self::simple_array_local`] for `@`. The `my %h = <pairs>`
    /// declaration lane (`vm_decl_hash_lane.rs`) serves only such a slot.
    #[inline]
    pub fn simple_hash_local(self) -> bool {
        self.0 & Self::SIMPLE_HASH_LOCAL != 0
    }

    /// True if the slot's name is a *plain lexical* — see
    /// `Compiler::is_plain_lexical_name` for the exact predicate. Was
    /// `CompiledCode::plain_locals[idx]`.
    #[inline]
    pub fn plain_local(self) -> bool {
        self.0 & Self::PLAIN_LOCAL != 0
    }

    /// True if every declaration of the slot is a readonly sigilless term
    /// (`my \k = EXPR` with a non-variable `EXPR`, `TermMark::Readonly`) and
    /// at least one exists: the term is bound to a value, never to a
    /// container, so it is readonly by construction (ADR-17376). A parameter,
    /// a bound term (`my \k = $x`) or any other declaration sharing the slot
    /// clears it.
    #[inline]
    pub fn readonly_term(self) -> bool {
        self.0 & (Self::READONLY_TERM | Self::OTHER_TERM_DECL | Self::BOUND_EXPR_TERM)
            == Self::READONLY_TERM
    }

    /// True if every declaration of the slot is a sigilless term bound to the
    /// result of a subscript or a call (`my \h = $cache{k}`, `my \m =
    /// f(...)`, `my \e = self.x`) and at least one exists. Such a term is
    /// bound to whatever the expression handed back: an element or accessor
    /// container (writable) or a plain value (readonly). It is never aliased
    /// to a caller variable by name, so its slot alone tells which
    /// (ADR-17376, "bound terms").
    #[inline]
    pub fn bound_expr_term(self) -> bool {
        self.0 & (Self::READONLY_TERM | Self::OTHER_TERM_DECL | Self::BOUND_EXPR_TERM)
            == Self::BOUND_EXPR_TERM
    }

    /// True if the slot is a `for ... -> $p` parameter's own hidden slot,
    /// bound per item with the item's value only
    /// (`ForLoopSpec::param_slot_only`, #19625). The parameter is readonly,
    /// and that is a fact of this slot rather than of an env mark: no
    /// operation may write through the slot, so a method call on it is
    /// compiled with a plain value receiver (`CallMethod`), which refuses a
    /// mutating method (an `is rw` invocant) the way rakudo refuses one on a
    /// readonly parameter.
    #[inline]
    pub fn readonly_loop_param(self) -> bool {
        self.0 & Self::READONLY_LOOP_PARAM != 0
    }

    /// True if the chunk stashes a body in `stmt_pool` that runs by name
    /// against the live env (anything but a compiled closure literal), so that
    /// body can name this slot without any op of the chunk saying so. Such a
    /// slot keeps its name-keyed metadata: a sigilless parameter bound into it
    /// keeps the env readonly marker (#19455).
    #[inline]
    pub fn named_by_stashed_body(self) -> bool {
        self.0 & Self::NAMED_BY_STASHED_BODY != 0
    }

    /// Record that a stashed by-name body can name the slot.
    #[inline]
    pub fn note_named_by_stashed_body(&mut self) {
        self.0 |= Self::NAMED_BY_STASHED_BODY;
    }

    /// Whether a statement of the chunk marks the slot's variable read-only by
    /// name after its declaration (`Stmt::MarkReadonly`: an unpacked loop or
    /// `given` parameter).
    #[inline]
    pub fn marked_readonly(self) -> bool {
        self.0 & Self::MARKED_READONLY != 0
    }

    /// Whether the slot is a read-only `$` parameter with a declared type
    /// below `Any` and `Cool` (`Int $x`). A type object it holds is what an
    /// element store cannot modify; without such a type the parameter is what
    /// is read-only.
    #[inline]
    pub fn typed_readonly_param(self) -> bool {
        self.0 & Self::TYPED_READONLY_PARAM != 0
    }

    /// Record that the slot is a typed read-only parameter's.
    #[inline]
    pub fn note_typed_readonly_param(&mut self) {
        self.0 |= Self::TYPED_READONLY_PARAM;
    }

    /// Record a read-only mark of the slot's variable.
    #[inline]
    pub fn note_marked_readonly(&mut self) {
        self.0 |= Self::MARKED_READONLY;
    }

    /// Record that the slot is a value-bound readonly loop parameter's.
    #[inline]
    pub fn note_readonly_loop_param(&mut self) {
        self.0 |= Self::READONLY_LOOP_PARAM;
    }

    /// Record a sigilless term declaration of the slot bound to a subscript's
    /// or a call's result.
    #[inline]
    pub fn note_bound_expr_term_decl(&mut self) {
        self.0 |= Self::BOUND_EXPR_TERM;
    }

    /// Record a readonly sigilless term declaration of the slot.
    #[inline]
    pub fn note_readonly_term_decl(&mut self) {
        self.0 |= Self::READONLY_TERM;
    }

    /// Record a binding of the slot that is not a readonly term declaration.
    #[inline]
    pub fn note_other_term_decl(&mut self) {
        self.0 |= Self::OTHER_TERM_DECL;
    }

    /// True if a store into the slot may take the plain-scalar fast path in
    /// `exec_set_local_op` — see `Compiler::is_simple_scalar_store_name`. A
    /// strict subset of [`Self::plain_local`]. Was
    /// `CompiledCode::simple_scalar_locals[idx]`.
    #[inline]
    pub fn simple_scalar_local(self) -> bool {
        self.0 & Self::SIMPLE_SCALAR_LOCAL != 0
    }
}

/// What a slot's own declarations settle about its type constraint, as far as
/// the scalar-store fast path is concerned.
///
/// `my int $i` fixes `$i`'s constraint at its declaration, and the compiler is
/// the one that reads it. Before this, every store to `$i` re-derived it at run
/// time — hash `__mutsu_type::i`, walk the env chain, decode the `Str` it finds
/// — at ~130 instructions, **22% of the store and 9% of an `nqp::add_i` loop**,
/// to re-learn a fact settled once at compile time
/// ([#8877](https://github.com/tokuhirom/mutsu/issues/8877)).
///
/// The variants are deliberately coarse, because the store asks exactly one
/// question — `native_typed_store_is_identity`, "would the typed branch leave
/// this value alone?" — and its answer depends only on which native family the
/// constraint belongs to, never on the spelling.
///
/// **The env entry is not retired.** It stays the source of truth for the ~120
/// other readers, and the fallback here: a slot whose constraint this chunk did
/// not declare, or declared in a way the bake cannot describe, reads
/// [`Self::Unrecorded`] / [`Self::Conflicting`] and probes exactly as before.
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub enum DeclaredConstraint {
    /// No declaration in this chunk registers a constraint for this slot — ask
    /// the env. Every slot starts here, and a slot the chunk merely *uses* (a
    /// free variable, a parameter, a compiler temporary) stays here: the
    /// constraint, if there is one, belongs to whatever declared it.
    #[default]
    Unrecorded,
    /// This chunk declares the slot with **no** constraint (`my $x`,
    /// `my @a`): a store has none to check, whatever a same-named variable
    /// elsewhere (a caller's `my Int $x`) recorded under the name
    /// (ADR-13757).
    Untyped,
    /// `int` / `int64`.
    NativeInt,
    /// `str`.
    NativeStr,
    /// `num` / `num64`.
    NativeNum,
    /// A constraint outside the five above — `Int`, `int8`, a class, a subset
    /// name. The typed branch always has real work to do for it (the narrow
    /// widths wrap, everything else type-checks), so the fast path can decline
    /// without asking the env, which is what the probe concluded anyway.
    NonNative,
    /// This chunk declares the variable (a typed parameter, a typed `@`/`%`
    /// declaration) without settling a constraint the store fast paths can
    /// use. Only the compile-time fold sees it: it makes a later *untyped*
    /// declaration of the same slot [`Self::Conflicting`] instead of letting
    /// the first-recorded `Unrecorded` give way to `Untyped`, and it is
    /// folded to [`Self::Unrecorded`] on the slot, so no reader sees it.
    Declared,
    /// Two *different* constraints were recorded for the same slot, or a trait
    /// that can rewrite the constraint at run time was applied to it. The
    /// default build gives a nested `my $x` the **outer** slot
    /// (`Compiler::declare_local`), so `{ my int $i } { my Int $i }` really is
    /// one slot with two constraints; the env, which is scoped, can tell them
    /// apart and the bake cannot. Falls back to the probe.
    Conflicting,
    /// `uint` / `uint64`. (Last, so the variants before it keep their
    /// encoded index in a precompiled unit.)
    NativeUint,
}

impl DeclaredConstraint {
    /// Classify a declaration's constraint text.
    ///
    /// The comparison is against the same string the env entry will hold:
    /// `Interpreter::parse_container_constraint` stores a scalar's constraint
    /// as the trimmed raw text, so a bake that trims matches it exactly.
    pub fn classify(tc: &str) -> Self {
        match tc.trim() {
            "int" | "int64" => DeclaredConstraint::NativeInt,
            "uint" | "uint64" => DeclaredConstraint::NativeUint,
            "str" => DeclaredConstraint::NativeStr,
            "num" | "num64" => DeclaredConstraint::NativeNum,
            _ => DeclaredConstraint::NonNative,
        }
    }

    /// Fold another declaration's classification into this slot's record.
    /// Agreement keeps the record, disagreement poisons it, and
    /// [`Self::Conflicting`] is absorbing — a trait poisons a slot whose
    /// deferred `is default(...)` type registration is emitted *after* it.
    pub fn merge(&mut self, other: Self) {
        *self = match *self {
            DeclaredConstraint::Unrecorded => other,
            DeclaredConstraint::Conflicting => DeclaredConstraint::Conflicting,
            cur if cur == other => cur,
            _ => DeclaredConstraint::Conflicting,
        };
    }
}

/// One local slot's compile-time-settled metadata. `CompiledCode::binding_descs`
/// holds one per entry of `CompiledCode::locals`, same index.
///
/// The two `Option<Symbol>` fields are `None` until
/// [`crate::opcode::CompiledCode::compute_locals_sym`] runs (deliberately —
/// see that method), at which point every slot gets `Some`. Each accessor on
/// `CompiledCode` (`alias_sym`, `readonly_sym`) falls back to deriving the
/// key from the slot's name on a `None`, exactly as it did when the field was
/// a separate, possibly-shorter `Vec<Symbol>`.
#[derive(Debug, Clone, Copy, Default, bincode::Encode, bincode::Decode)]
#[bincode(decode_context = "crate::precomp_codec::DecodeCtx")]
pub struct BindingDesc {
    /// The interned `__mutsu_sigilless_alias::<name>` env key.
    pub alias_sym: Option<Symbol>,
    /// The interned `__mutsu_sigilless_readonly::<name>` env key.
    pub readonly_sym: Option<Symbol>,
    /// What this slot's own declarations settle about its type constraint —
    /// see [`DeclaredConstraint`]. `Unrecorded` (the default) means "ask the
    /// env", which is what every slot did before.
    pub declared_constraint: DeclaredConstraint,
    /// This chunk declares the slot's variable itself: a `my`/`state`
    /// declaration of any sigil, or a parameter that does not alias the
    /// caller's container (not sigilless, `is rw` or `is raw`). Its type
    /// record, if it has one, was written in the frame that runs this chunk,
    /// so a lookup of it never continues into the frames that called it
    /// (ADR-13757 step 4). `false` for a slot the chunk only uses (a free
    /// variable, an aliasing parameter, a compiler temporary).
    pub declared_here: bool,
    /// The slot holds a plain `my` variable this chunk declares, under a name
    /// no parameter or free variable of the chunk shares: a frame entry does
    /// not seed it from the env by name (ADR-12529 §2.3). A name lookup there
    /// finds a caller's same-named variable, or the outer one the declaration
    /// shadows, never this one, which its own declaration initializes
    /// (#13613: a hoisted nested sub's alias boxed the program's `@u` through
    /// the routine's own `my @u` slot).
    pub fresh_local: bool,
    /// The constant-pool index of the constraint text every declaration of
    /// this plain-scalar slot spells, when they all spell the same plain
    /// builtin name (`Int`, `Str`, `int`) and nothing can rebind the slot
    /// after its declaration (#14702). A reader answers the slot's constraint
    /// from it, without probing the frame's `__mutsu_type::` record, as long
    /// as the declaration site's run-time fact still holds (the name is not
    /// shadowed by a user type, a type capture or a package alias:
    /// `type_decl_constraint_is_plain_builtin`).
    pub local_constraint: Option<u32>,
    pub flags: BindingFlags,
}

/// The constraint text a chunk's declarations of one name spell, collected
/// while the chunk compiles and folded into [`BindingDesc::local_constraint`].
#[derive(Debug, Clone, Copy, Default, PartialEq, Eq)]
pub enum DeclaredConstraintText {
    /// No typed declaration of the name.
    #[default]
    None,
    /// Every typed declaration spells the constant at this index.
    One(u32),
    /// Two declarations spell different texts, or one cannot be baked.
    Conflicting,
}

/// A name's compile-time declaration record: its [`DeclaredConstraint`] and
/// the text behind it ([`DeclaredConstraintText`]).
#[derive(Debug, Clone, Copy, Default)]
pub struct PendingDeclaredConstraint {
    pub constraint: DeclaredConstraint,
    pub text: DeclaredConstraintText,
}

impl BindingDesc {
    #[inline]
    pub fn new(flags: BindingFlags) -> Self {
        BindingDesc {
            flags,
            ..Default::default()
        }
    }
}

/// Whether the local `name` is the hidden slot of a `for` loop's parameter.
// Cost: O(1).
pub fn is_hidden_for_param(name: &str) -> bool {
    name.starts_with("__mutsu_for_param_") || name.starts_with("__mutsu_for_mparam_")
}
