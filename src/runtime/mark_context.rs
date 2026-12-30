//! The "mark context" one-shot flag family, packed into one word.
//!
//! `MarkBindContext` and its siblings are compiler-emitted opcodes that set a
//! single interpreter-wide flag immediately before a `:=`/vardecl target's own
//! store op, to be consumed by that very next store. Because a real call can
//! sit between the mark and its consumer, every call-dispatch path has to
//! isolate the whole family across the call boundary
//! ([`crate::vm::vm_call_state_guard::MarkContextGuard`]).
//!
//! Each flag used to be its own `Box<Cell<bool>>` field on `Interpreter`. That
//! made the guard ten raw pointers plus ten saved values — ~120 bytes of the
//! hot positional-light call's stack frame, ~20 loads to construct and ~10
//! stores to drop, per call, for a family that is all-false at essentially
//! every call boundary (#7738).
//!
//! Packing the nine booleans into one `u16` bitfield, in the *same* heap
//! allocation as the one non-`Copy` member (`array_share_source`), turns the
//! guard into one pointer, one `u16` and one `Option<String>`: save is a single
//! load, clear a single store, restore a single store.
//!
//! The `Box` indirection is load-bearing and must stay — see
//! [`crate::vm::vm_call_state_guard`]'s module doc ("v3"): the guard's `Drop`
//! reaches this state through a raw pointer, and only a heap allocation
//! *separate* from `Interpreter`'s own survives the Stacked-Borrows retag that
//! every later `&mut self` call performs over `Interpreter`'s whole byte range.
//! Collapsing ten such allocations into one keeps that property (it is still
//! one `Box`, disjoint from `Interpreter`) while paying for one pointer chase
//! instead of ten.

use std::cell::Cell;

/// Bit positions in [`MarkContextState::flags`].
///
/// The values are private to this module: every reader goes through the
/// [`crate::runtime::Interpreter`] accessor for its flag, which hands out a
/// [`MarkFlag`] bound to the right bit.
pub(crate) mod bit {
    pub(crate) const BIND: u16 = 1 << 0;
    pub(crate) const SCALAR_BIND: u16 = 1 << 1;
    pub(crate) const PARAM_RAW_BIND: u16 = 1 << 2;
    pub(crate) const ACCESSOR_REF: u16 = 1 << 3;
    pub(crate) const REBIND: u16 = 1 << 4;
    pub(crate) const CONSTANT: u16 = 1 << 5;
    pub(crate) const ARRAY_SHARE: u16 = 1 << 6;
    pub(crate) const EXPLICIT_INITIALIZER: u16 = 1 << 7;
    pub(crate) const VARDECL: u16 = 1 << 8;
    pub(crate) const DECL_TYPECHECKED: u16 = 1 << 9;
    pub(crate) const SHAPED_DECL: u16 = 1 << 10;
    pub(crate) const TRAIT_INIT: u16 = 1 << 11;
    pub(crate) const SIGILLESS_STORE: u16 = 1 << 12;
    pub(crate) const BOUND_VALUE: u16 = 1 << 13;
    pub(crate) const VALUES_READ: u16 = 1 << 14;
    pub(crate) const ITEM_ARG_CONTAINER: u16 = 1 << 15;
}

/// The whole mark-context flag family in one allocation.
#[derive(Default)]
pub(crate) struct MarkContextState {
    /// The boolean flags, one per [`bit`] constant.
    pub(crate) flags: Cell<u16>,
    /// Slice 2a/2b (`docs/scalar-array-sharing.md`): the source variable name
    /// whose container the upcoming `SetLocal`/`AssignExpr` should share (set
    /// by `MarkArrayShareSource`). `@z`/`%h` for a whole-container RHS
    /// (`$n = @z`), or a scalar name for a chained share (`$r = $q`); the
    /// runtime only shares when that source holds a container/`ContainerRef`
    /// (so a plain `$x = $y` stays a copy).
    ///
    /// Not `Copy`, so it stays a `Cell<Option<String>>` of its own rather than
    /// joining the bitfield — but it lives in this same allocation, so the
    /// guard still needs only one raw pointer.
    pub(crate) share_source: Cell<Option<String>>,
}

impl MarkContextState {
    /// Save the whole family and clear it, as a call boundary does: every
    /// member is a one-shot mark.
    #[inline]
    ///
    /// [`bit::ACCESSOR_REF`] is dropped rather than saved (ADR-21711 E2): its
    /// consumer is the method-call op that a `Mark*` op immediately precedes,
    /// which takes it at entry, before any path that reaches a call
    /// boundary. A bit still set here was never consumed, and restoring it
    /// after the call would hand it to an unrelated later call.
    pub(crate) fn take_all(&self) -> (u16, Option<String>) {
        let flags = self.flags.get() & !bit::ACCESSOR_REF;
        self.flags.set(0);
        // `Cell::take` on a `None` is a 24-byte move either way; there is no
        // cheaper peek on a `Cell`, and the bit that would gate it
        // (`ARRAY_SHARE`) is set independently of the source (`SetLocal`
        // consumes the flag but leaves the name behind).
        (flags, self.share_source.take())
    }

    /// Every member a store consumes.
    const CONSUMED_BY_STORE: u16 = bit::BIND
        | bit::SCALAR_BIND
        | bit::PARAM_RAW_BIND
        | bit::REBIND
        | bit::CONSTANT
        | bit::ARRAY_SHARE
        | bit::EXPLICIT_INITIALIZER
        | bit::VARDECL
        | bit::DECL_TYPECHECKED
        | bit::SHAPED_DECL
        | bit::TRAIT_INIT
        | bit::SIGILLESS_STORE
        | bit::BOUND_VALUE;

    /// Whether *no* store-flavour mark is pending: the next store is a plain
    /// `=` into an already-declared variable, with no bind, rebind, `constant`,
    /// declaration, initializer or array-share flavour to apply.
    ///
    /// One load and one test, and — because there is then nothing to clear —
    /// it leaves the word alone, which is what lets the plain-scalar store fast
    /// path decide its whole flavour question before it touches the stack.
    #[inline]
    pub(crate) fn store_flags_clear(&self) -> bool {
        self.flags.get() & Self::CONSUMED_BY_STORE == 0
    }

    /// Whether the pending marks are exactly those of a plain scalar
    /// DECLARATION's store: `vardecl`, optionally with the explicit-initializer,
    /// declaration-typechecked and array-share marks the declaring ops set, and
    /// no bind, rebind, `constant`, shaped or raw-param flavour. One load and
    /// two tests; leaves the word alone, like [`Self::store_flags_clear`].
    #[inline]
    pub(crate) fn only_declaration_marks(&self) -> bool {
        const ALLOWED: u16 = bit::VARDECL
            | bit::EXPLICIT_INITIALIZER
            | bit::DECL_TYPECHECKED
            | bit::ARRAY_SHARE
            | bit::TRAIT_INIT;
        let pending = self.flags.get() & Self::CONSUMED_BY_STORE;
        pending & bit::VARDECL != 0 && pending & !ALLOWED == 0
    }

    /// [`Self::only_declaration_marks`] for a sigilless term declaration,
    /// which also compiles in constant context (ADR-17376).
    // Cost: O(1).
    pub(crate) fn only_term_declaration_marks(&self) -> bool {
        const ALLOWED: u16 = bit::VARDECL
            | bit::EXPLICIT_INITIALIZER
            | bit::DECL_TYPECHECKED
            | bit::CONSTANT
            | bit::TRAIT_INIT;
        let pending = self.flags.get() & Self::CONSUMED_BY_STORE;
        pending & bit::VARDECL != 0 && pending & !ALLOWED == 0
    }

    /// [`Self::only_term_declaration_marks`] for a sigilless term bound to a
    /// subscript's or a call's result, which the declaration binds
    /// (`MarkBindContext`) rather than assigns (ADR-17376, "bound terms").
    // Cost: O(1).
    pub(crate) fn only_bound_term_declaration_marks(&self) -> bool {
        const ALLOWED: u16 = bit::VARDECL
            | bit::EXPLICIT_INITIALIZER
            | bit::DECL_TYPECHECKED
            | bit::CONSTANT
            | bit::BIND
            | bit::TRAIT_INIT
            | bit::BOUND_VALUE;
        let pending = self.flags.get() & Self::CONSUMED_BY_STORE;
        pending & bit::VARDECL != 0 && pending & !ALLOWED == 0
    }

    /// [`Self::only_bound_term_declaration_marks`] for a term bound to a
    /// variable (`my \z = $w`): the bind mark is there, and the source is not
    /// a value.
    // Cost: O(1).
    pub(crate) fn only_term_alias_declaration_marks(&self) -> bool {
        const REQUIRED: u16 = bit::VARDECL | bit::BIND;
        let pending = self.flags.get();
        pending & REQUIRED == REQUIRED
            && pending & bit::BOUND_VALUE == 0
            && self.only_bound_term_declaration_marks()
    }

    /// [`Self::only_scalar_bind_declaration_marks`] for a variable source
    /// (`my $x := $y`), whose compile adds the plain bind mark.
    // Cost: O(1).
    pub(crate) fn only_scalar_var_bind_declaration_marks(&self) -> bool {
        const REQUIRED: u16 = bit::VARDECL | bit::SCALAR_BIND | bit::BIND;
        const ALLOWED: u16 = REQUIRED | bit::DECL_TYPECHECKED;
        let pending = self.flags.get() & Self::CONSUMED_BY_STORE;
        pending & REQUIRED == REQUIRED && pending & !ALLOWED == 0
    }

    /// [`Self::only_scalar_var_bind_declaration_marks`] for an `@` or `%`
    /// variable (`my @b := @a`).
    // Cost: O(1).
    pub(crate) fn only_var_bind_declaration_marks(&self) -> bool {
        const REQUIRED: u16 = bit::VARDECL | bit::BIND;
        const ALLOWED: u16 = REQUIRED | bit::DECL_TYPECHECKED;
        let pending = self.flags.get() & Self::CONSUMED_BY_STORE;
        pending & REQUIRED == REQUIRED && pending & !ALLOWED == 0
    }

    /// [`Self::only_declaration_marks`] for a `$` scalar's `:=` declaration
    /// (`my $x := EXPR`): the declaration and its scalar-bind mark, with no
    /// plain bind, rebind, `constant`, shaped, raw-param or array-share
    /// flavour.
    // Cost: O(1).
    pub(crate) fn only_scalar_bind_declaration_marks(&self) -> bool {
        const REQUIRED: u16 = bit::VARDECL | bit::SCALAR_BIND;
        const ALLOWED: u16 = REQUIRED | bit::DECL_TYPECHECKED;
        let pending = self.flags.get() & Self::CONSUMED_BY_STORE;
        pending & REQUIRED == REQUIRED && pending & !ALLOWED == 0
    }

    /// [`Self::only_scalar_bind_declaration_marks`] for the temporary a call's
    /// result is bound to, whose bind also asks for the container itself
    /// (`MarkBindContext`).
    // Cost: O(1).
    pub(crate) fn only_result_bind_marks(&self) -> bool {
        const REQUIRED: u16 = bit::VARDECL | bit::SCALAR_BIND;
        const ALLOWED: u16 = REQUIRED | bit::DECL_TYPECHECKED | bit::BIND;
        let pending = self.flags.get() & Self::CONSUMED_BY_STORE;
        pending & REQUIRED == REQUIRED && pending & !ALLOWED == 0
    }

    /// Whether the marks a store would consume are exactly a statement-level
    /// scalar rebind's (`MarkScalarBindContext; MarkRebindContext`), the
    /// shape `BindLocalValue`'s slot path serves (ADR-9291 D3).
    // Cost: O(1).
    pub(crate) fn only_scalar_rebind_marks(&self) -> bool {
        const WANT: u16 = bit::SCALAR_BIND | bit::REBIND;
        self.flags.get() & Self::CONSUMED_BY_STORE == WANT
    }

    /// Whether no mark a store consumes is pending: a `BindLocalValue` whose
    /// two bind marks were folded into it serves its slot path only then.
    // Cost: O(1).
    pub(crate) fn no_store_marks(&self) -> bool {
        self.flags.get() & Self::CONSUMED_BY_STORE == 0
    }

    /// Snapshot the flag word and clear everything a store consumes, in one
    /// load and one store. See [`MarkFlags`].
    #[inline]
    pub(crate) fn consume_for_store(&self) -> MarkFlags {
        let w = self.flags.get();
        self.flags.set(w & !Self::CONSUMED_BY_STORE);
        MarkFlags(w)
    }

    /// Restore what [`MarkContextState::take_all`] saved.
    #[inline]
    pub(crate) fn restore_all(&self, flags: u16, share_source: Option<String>) {
        self.flags.set(flags);
        self.share_source.set(share_source);
    }
}

/// The mark flags as one `SetLocal`/`SetGlobal` consumer sees them: a snapshot
/// of the whole word taken at the moment the store consumed (and cleared) it.
///
/// A store reads seven or eight members of the family and then clears every
/// one — each `Mark*` op's flag is defined to be consumed by the very next
/// store. With the family packed, that is one load and one store instead of
/// eight of each, which is why this snapshot type exists rather than eight
/// separate [`MarkFlag`] reads.
#[derive(Clone, Copy, Debug)]
pub(crate) struct MarkFlags(u16);

impl MarkFlags {
    #[inline]
    pub(crate) fn bind(self) -> bool {
        self.0 & bit::BIND != 0
    }
    #[inline]
    pub(crate) fn scalar_bind(self) -> bool {
        self.0 & bit::SCALAR_BIND != 0
    }
    #[inline]
    pub(crate) fn param_raw_bind(self) -> bool {
        self.0 & bit::PARAM_RAW_BIND != 0
    }
    #[inline]
    pub(crate) fn rebind(self) -> bool {
        self.0 & bit::REBIND != 0
    }
    #[inline]
    pub(crate) fn constant(self) -> bool {
        self.0 & bit::CONSTANT != 0
    }
    #[inline]
    pub(crate) fn array_share(self) -> bool {
        self.0 & bit::ARRAY_SHARE != 0
    }
    #[inline]
    pub(crate) fn explicit_initializer(self) -> bool {
        self.0 & bit::EXPLICIT_INITIALIZER != 0
    }
    #[inline]
    pub(crate) fn vardecl(self) -> bool {
        self.0 & bit::VARDECL != 0
    }
    #[inline]
    pub(crate) fn decl_typechecked(self) -> bool {
        self.0 & bit::DECL_TYPECHECKED != 0
    }
    #[inline]
    pub(crate) fn shaped_decl(self) -> bool {
        self.0 & bit::SHAPED_DECL != 0
    }
    #[inline]
    pub(crate) fn trait_init(self) -> bool {
        self.0 & bit::TRAIT_INIT != 0
    }
}

/// One flag of [`MarkContextState::flags`], addressed as if it were still its
/// own `Cell<bool>`.
///
/// Zero-cost: a shared borrow plus a compile-time-constant mask, so
/// `interp.bind_context().get()` compiles to the same load-and-test the
/// separate-`Cell` field did, minus one pointer chase.
#[derive(Clone, Copy)]
pub(crate) struct MarkFlag<'a> {
    word: &'a Cell<u16>,
    mask: u16,
}

impl<'a> MarkFlag<'a> {
    #[inline]
    pub(crate) fn new(word: &'a Cell<u16>, mask: u16) -> Self {
        MarkFlag { word, mask }
    }

    #[inline]
    pub(crate) fn get(self) -> bool {
        self.word.get() & self.mask != 0
    }

    #[inline]
    pub(crate) fn set(self, value: bool) {
        let w = self.word.get();
        self.word
            .set(if value { w | self.mask } else { w & !self.mask });
    }

    /// Read the flag and clear it.
    #[inline]
    pub(crate) fn take(self) -> bool {
        let w = self.word.get();
        self.word.set(w & !self.mask);
        w & self.mask != 0
    }
}

/// The per-flag accessors. Each hands out a `MarkFlag` bound to its bit, so
/// a call site reads exactly as it did when every flag was its own
/// `Box<Cell<bool>>` field: `self.vardecl_context().get()`,
/// `self.bind_context().set(true)`.
impl crate::runtime::Interpreter {
    /// Set by `MarkAccessorRefContext` (and the three run-time-gated
    /// `Mark*RefContext` producers) immediately before a `CallMethod(Mut)`
    /// whose result is wanted as a container (`:=` bind RHS / `.VAR` chain).
    /// Consumed and cleared by that call op at its entry (ADR-21711 E2); a
    /// call boundary drops it (see [`MarkContextState::take_all`]).
    #[inline]
    pub(crate) fn accessor_ref(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::ACCESSOR_REF)
    }

    /// Whether the parameter the next `$.attr` argument goes to binds a
    /// container. Set or cleared by every `MarkRwArgRefContext*` op, and
    /// consumed by the `ItemizeArg` after the accessor call.
    #[inline]
    pub(crate) fn item_arg_container(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::ITEM_ARG_CONTAINER)
    }

    /// Set by `MarkValuesReadContext`, with a plain Hash on top of the stack,
    /// just before the `CallMethod` of `.values`. Consumed by the element
    /// view lane (`vm_collection_view_lane`), which every such call reaches.
    #[inline]
    pub(crate) fn values_read(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::VALUES_READ)
    }

    /// Set by `MarkBindContext` just before a `:=` target's own store op.
    #[inline]
    pub(crate) fn bind_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::BIND)
    }

    #[inline]
    /// Forget the marks for a store that a loop exit in its source skips
    /// (`$q := ($i == 2 and next)`).
    // Cost: O(1).
    pub(crate) fn drop_pending_marks(&self) {
        self.mark_ctx.take_all();
    }

    pub(crate) fn scalar_bind_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::SCALAR_BIND)
    }

    /// Set by `MarkParamRawBindContext` just before the SetLocal/SetGlobal of
    /// an assignment whose target is a sigilless binding (`-> \v` loop-param
    /// bind statements, writes through a sigilless alias). Its ONLY effect is
    /// to skip scalar-store itemization — a sigilless name is a non-container
    /// alias, so the stored value must stay bare. No other bind semantics.
    #[inline]
    pub(crate) fn param_raw_bind_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::PARAM_RAW_BIND)
    }

    #[inline]
    pub(crate) fn rebind_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::REBIND)
    }

    #[inline]
    pub(crate) fn constant_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::CONSTANT)
    }

    /// Slice 2a (`docs/scalar-array-sharing.md`): set by `MarkArrayShareContext`
    /// just before a `SetLocal` for `$scalar = @arr` / `$scalar = %hash`. Tells
    /// the assignment to promote the source container to a shared `ContainerRef`
    /// cell (raku reference semantics) rather than snapshotting it.
    #[inline]
    pub(crate) fn array_share_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::ARRAY_SHARE)
    }

    #[inline]
    pub(crate) fn explicit_initializer_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::EXPLICIT_INITIALIZER)
    }

    #[inline]
    pub(crate) fn vardecl_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::VARDECL)
    }

    /// Set by a `TypeCheck` that fully matched the value against its type;
    /// honoured only by the declaration store fused right after it
    /// (`SetLocalDecl { typechecked: true }`), which then skips its own match
    /// (a `where` predicate must run once per assignment). Every other
    /// declaration store clears it.
    #[inline]
    pub(crate) fn decl_typechecked_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::DECL_TYPECHECKED)
    }

    /// Set by `MarkShapedDeclContext` just before the store of a shaped
    /// declaration (`my @a[5] = ...`), so the store keeps the declared shape
    /// instead of stripping it the way an unshaped value copy (`my @u =
    /// @shaped`) does.
    #[inline]
    pub(crate) fn shaped_decl_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::SHAPED_DECL)
    }

    /// Set by `StashVarDeclInit` just before the store of an `@`/`%`
    /// declaration whose type-named `is` trait (`ApplyVarTrait`) is handed the
    /// initializer as written. The store leaves the declaration's container
    /// questions (the QuantHash bind marker, the bound type constraint) to that
    /// trait instead of settling them itself.
    #[inline]
    pub(crate) fn trait_init_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::TRAIT_INIT)
    }

    /// Set by `CheckReadOnly` when the assignment it guards is to a readonly
    /// sigilless term (or `constant`) bound to an object with a user `STORE`,
    /// or to a mutable aggregate: the store right after it assigns *through*
    /// the bound value instead of refusing. `CheckReadOnly` is emitted after
    /// the RHS, immediately before that store.
    #[inline]
    pub(crate) fn sigilless_store_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::SIGILLESS_STORE)
    }

    /// Set by `MarkSigillessBindSource` when a sigilless declaration's bind
    /// source is a plain value (no container to alias), for the store that
    /// follows: its bound-term lane takes only such a declaration.
    #[inline]
    pub(crate) fn bound_value_context(&self) -> MarkFlag<'_> {
        MarkFlag::new(&self.mark_ctx.flags, bit::BOUND_VALUE)
    }

    /// The one non-`Copy` member of the family — see
    /// `MarkContextState::share_source`.
    #[inline]
    pub(crate) fn array_share_source(&self) -> &Cell<Option<String>> {
        &self.mark_ctx.share_source
    }

    /// Whether an array-share source is pending for the next store, left in
    /// place for that store to take.
    // Cost: O(1).
    #[inline]
    pub(crate) fn array_share_source_pending(&self) -> bool {
        let source = self.mark_ctx.share_source.take();
        let pending = source.is_some();
        self.mark_ctx.share_source.set(source);
        pending
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn flags_are_independent() {
        let st = MarkContextState::default();
        let bind = MarkFlag::new(&st.flags, bit::BIND);
        let vardecl = MarkFlag::new(&st.flags, bit::VARDECL);
        assert!(!bind.get());
        assert!(!vardecl.get());

        bind.set(true);
        assert!(bind.get());
        assert!(!vardecl.get(), "setting one flag must not set another");

        vardecl.set(true);
        bind.set(false);
        assert!(!bind.get());
        assert!(vardecl.get(), "clearing one flag must not clear another");
    }

    /// Every bit constant is distinct — a duplicated mask would silently alias
    /// two unrelated flags.
    #[test]
    fn bits_are_distinct() {
        let all = [
            bit::BIND,
            bit::SCALAR_BIND,
            bit::PARAM_RAW_BIND,
            bit::REBIND,
            bit::CONSTANT,
            bit::ARRAY_SHARE,
            bit::EXPLICIT_INITIALIZER,
            bit::VARDECL,
            bit::DECL_TYPECHECKED,
            bit::SHAPED_DECL,
            bit::TRAIT_INIT,
            bit::SIGILLESS_STORE,
            bit::BOUND_VALUE,
        ];
        let mut seen: u16 = 0;
        for b in all {
            assert_eq!(b.count_ones(), 1, "each flag owns exactly one bit");
            assert_eq!(seen & b, 0, "bit {b:#x} is used twice");
            seen |= b;
        }
    }

    #[test]
    fn take_all_clears_and_restore_puts_back() {
        let st = MarkContextState::default();
        MarkFlag::new(&st.flags, bit::REBIND).set(true);
        MarkFlag::new(&st.flags, bit::ARRAY_SHARE).set(true);
        st.share_source.set(Some("@z".to_string()));

        let (flags, src) = st.take_all();
        assert_eq!(st.flags.get(), 0, "the callee starts with a clear family");
        assert_eq!(st.share_source.take(), None);

        // A callee's own leftovers are discarded by the restore.
        MarkFlag::new(&st.flags, bit::BIND).set(true);
        st.share_source.set(Some("%callee".to_string()));
        st.restore_all(flags, src);

        assert!(MarkFlag::new(&st.flags, bit::REBIND).get());
        assert!(MarkFlag::new(&st.flags, bit::ARRAY_SHARE).get());
        assert!(!MarkFlag::new(&st.flags, bit::BIND).get());
        assert_eq!(st.share_source.take(), Some("@z".to_string()));
    }
}
