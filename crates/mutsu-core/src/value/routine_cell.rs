//! A routine's composition cell (ADR-11827).
//!
//! In rakudo a `Routine` is an object, and `$r does R` reblesses it in place:
//! every alias, every role argument that captured it and the registry entry
//! see `R`. mutsu's `does` builds a `Value::Mixin` around the code object, so
//! the composition has to live somewhere every value of the same routine
//! shares. That is this cell: one per routine, held by every `SubData` of it
//! (and by a named routine's `FunctionDef`, which rebuilds share), written by
//! `does` and read wherever a routine is dispatched on or role-checked.
//!
//! The cell is shared across Raku threads, so it is behind a lock; a routine
//! never mixed into pays one relaxed atomic load (`composed`).

use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, LazyLock, OnceLock, RwLock};

mod do_target;

use super::MixinOverrides;
use crate::gc::Gc;
use crate::symbol::Symbol;

#[derive(Default)]
struct Inner {
    /// The multi-method family of a first-class candidate. This is reflection
    /// provenance, independent of the code object's call and state identity.
    method_family: std::sync::OnceLock<(Symbol, Symbol)>,
    /// Set once a composition is stored; never cleared.
    composed: AtomicBool,
    overrides: RwLock<Option<Gc<MixinOverrides>>>,
    /// The compositions layered around `overrides`, innermost first: a role
    /// the routine already does, composed into it again (`Sub+{R}+{R}`,
    /// #20004).
    layers: RwLock<Vec<Gc<MixinOverrides>>>,
    /// The composition the routine had when a running program first mixed into
    /// it: what its declaration gave it, which every clone made by a later
    /// entry of its scope starts from ([`RoutineCell::note_run_time_mixin`]).
    declared_composition: std::sync::OnceLock<Vec<Gc<MixinOverrides>>>,
    /// A `Signature` bound to the routine's `Code.$!signature`
    /// (`nqp::bindattr($r, Code, '$!signature', $sig)`, upstream
    /// NativeCall's `nativecast(Signature, $ptr)`), which `.signature`
    /// answers from then on.
    signature: RwLock<Option<super::Value>>,
    /// The `Signature` object `.signature` first materialized for the
    /// routine: one per declaration, as rakudo's `Code.$!signature` is, so a
    /// trait that edits its `Parameter`s through the MOP is seen by every
    /// later value of the routine (a `multi` candidate's `.candidates` entry
    /// included, #20040).
    signature_object: RwLock<Option<super::Value>>,
    /// The type object the routine's return-type spelling names in its
    /// declaring scope (a `my class` storage name, an imported or `constant`
    /// type term), recorded where that scope is visible so `.returns` asked
    /// from elsewhere -- upstream NativeCall's `$routine.returns` -- answers
    /// the same type.
    return_type: RwLock<Option<super::Value>>,
    /// Parameter type spellings that name a constant *value* in the
    /// declaring scope (`my constant P = C[Int]; sub f(P $x)`), with that
    /// value: rakudo makes it the parameter's post-constraint. Recorded by
    /// the in-sequence registration, where the constant is assigned (#21092).
    value_constraints: RwLock<Vec<(Symbol, super::Value)>>,
    /// The name `Code.set_name` / `nqp::setcodename` gave the routine. Every
    /// `&foo` read of a named routine builds a fresh `SubData` from its
    /// registry entry, so a rename written into one of those would be lost on
    /// the next read; the cell is what they all share (#11844).
    renamed: RwLock<Option<Symbol>>,
    /// Set once a rename is stored; never cleared.
    has_renamed: AtomicBool,
    /// The `Routine.prec` an operator's `is equiv/tighter/looser/assoc` traits
    /// declared. A first-class `Sub` outlives its registry entry (an operator
    /// declared inside `sub EXPORT` and exported through the returned `Map`),
    /// so `.prec` cannot be read back from the registry alone.
    op_prec: std::sync::OnceLock<crate::op_prec::OpPrec>,
    /// The core traits the declaration wrote that a method of the object
    /// answers (`.is-pure`). Unset for a routine with none.
    declared_traits: std::sync::OnceLock<DeclaredTraits>,
    /// The state scope this code object runs in when it is not its own: an
    /// explicit `Mu.clone` makes a distinct code object (its own `SubData::id`)
    /// that shares the original's `state` variables (#15897). Unset for every
    /// other code object, whose state scope is its own identity.
    shared_state_scope: std::sync::OnceLock<u64>,
    /// Candidates `add_dispatchee` added to a dispatcher that captured its
    /// family (`(my multi f ...).dispatcher`): in rakudo the call mutates the
    /// dispatcher object, so every alias of it dispatches to them too.
    dispatchees: RwLock<Vec<super::Value>>,
    /// Set once a dispatchee is added; never cleared.
    has_dispatchees: AtomicBool,
    /// The routine's `.wrap` chain (ADR-20889 W1): (handle id, wrapper),
    /// innermost first, outermost last. A `$!do` rebind is the innermost
    /// entry, under `code_do_attr::DO_BODY_HANDLE`. A wrap changes this code
    /// object only: a closure clone made per scope entry has a cell of its
    /// own, as rakudo's clone is a distinct object.
    wrappers: RwLock<Vec<(u64, super::Value)>>,
    /// Whether [`Self::wrappers`] holds an entry; cleared with the last one.
    has_wrappers: AtomicBool,
    /// Set once a first-class value of the routine (`&g`) was handed out:
    /// the next execution of its declaration makes a clone with a cell of
    /// its own, so a later `.wrap` of either clone leaves the other alone
    /// (ADR-20889 W1, #20889). Never set on a fork.
    handed_out: AtomicBool,
    /// The routine stands for a declaration that has not run yet: every clone
    /// a run of it makes takes over the wraps put on this one. Never set on a
    /// fork.
    ahead: AtomicBool,
    /// It was compiled outside the class body that declares it, so the
    /// declaration replaces it. Never set on a fork.
    stand_in: AtomicBool,
    /// The code object a by-name call of this routine dispatches through
    /// while its chain is a bound `$!do` body alone (`wrapped_sub_for_call`):
    /// that body never defers to the declared one, so the object built for
    /// the first call serves every later one. Cleared by every chain edit.
    do_call_target: RwLock<Option<super::Value>>,
    /// The instance id of the `Method` object the metaclass hands out for
    /// this method in each owning class (`.^find_method`, `.^lookup`,
    /// `.^methods`). The object is rebuilt whenever the lookup caches are
    /// cleared, but it is the same method: in rakudo it keeps its identity
    /// (`nqp::objectid`, `===`) for the life of the class (#18107). A role's
    /// method composed into two classes is two methods, hence per owner.
    method_object_ids: RwLock<Vec<(Symbol, u64)>>,
    /// A slang action's parse-time stand-in for a `proto` declaration: the
    /// nameless stand-in answers `is_dispatcher` as the proto it becomes
    /// (ADR-19903, #19949).
    proto_stand_in: AtomicBool,
    /// The cell of the multi family this routine anchors (the first-declared
    /// candidate of its family): the family's dispatcher, built afresh for
    /// each `&name` mention, keeps its `.wrap` chain here (ADR-20889 W1).
    family: std::sync::OnceLock<RoutineCell>,
    /// The package whose method table this method declaration's cell belongs
    /// to (ADR-21055 M1): set when the declaration is registered in a class
    /// or role. A method a role composes into a class is another method of
    /// that class, so the class's table forks the role's cell instead of
    /// sharing it, and a `.wrap` on one class's method leaves the other
    /// classes' alone. Unset for a cell that is no method declaration's.
    method_owner: std::sync::OnceLock<Symbol>,
}

/// Set once any routine has had a composition stored; never cleared. A
/// by-name call asks it before looking up the callee's cell, so a program that
/// never mixes into a routine pays one relaxed load per call for it.
static ANY_COMPOSED: AtomicBool = AtomicBool::new(false);

/// Set once any routine has had a wrapper stored; never cleared. ADR-0110
/// §3.3's guard: a program that wraps nothing pays one relaxed load for it.
static ANY_WRAPPED: AtomicBool = AtomicBool::new(false);

/// Set once any routine has had a wrapper other than a bound `$!do` body
/// stored; never cleared. A `$!do` rebind (NativeCall's `Native.setup` binds
/// one per `is native` routine) changes only what calls of that routine run,
/// so the fast paths that check no callee of their own ask this one (#22598).
static ANY_REWRAPPED: AtomicBool = AtomicBool::new(false);

/// The wrap-chain handle of a bound `$!do` body (`code_do_attr::DO_BODY_HANDLE`).
pub const DO_BODY_HANDLE: u64 = 0;

/// The core `is` traits of a routine that rakudo keeps as a role mixed into the
/// object, which then has a method of that name (#23411).
#[derive(Clone, Debug, Default, PartialEq, Eq)]
pub struct DeclaredTraits {
    pub pure: bool,
    pub nodal: bool,
    pub hidden_from_backtrace: bool,
    /// `is implementation-detail`: no role, `Code.is-implementation-detail`.
    pub implementation_detail: bool,
    /// The message of `is DEPRECATED`, empty for the bare trait.
    pub deprecated: Option<String>,
}

/// See the module docs. Cloning shares the cell: a clone of the handle is the
/// same routine. A Raku-level `.clone` of a routine takes [`Self::forked`].
///
/// The state is allocated when something is first recorded in it, or when the
/// handle is first cloned (from then on two handles must agree on it). A
/// closure value makes a cell each time it is created, and nearly none of them
/// is ever wrapped, renamed or mixed into (#23858). Until then every question
/// is answered from [`BLANK`], which nothing writes.
#[derive(Default)]
pub struct RoutineCell(OnceLock<Arc<Inner>>);

/// The state of a cell nothing was recorded in. Only [`RoutineCell::peek`]
/// hands it out, and only for reading.
static BLANK: LazyLock<Inner> = LazyLock::new(Inner::default);

impl Clone for RoutineCell {
    // Cost: O(1); allocates the state of a cell that has none yet.
    fn clone(&self) -> Self {
        Self(OnceLock::from(Arc::clone(self.inner())))
    }
}

impl std::fmt::Debug for RoutineCell {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.write_str("RoutineCell")
    }
}

impl RoutineCell {
    /// The cell's state for recording something in it.
    // Cost: O(1); one allocation the first time.
    #[inline]
    fn inner(&self) -> &Arc<Inner> {
        self.0.get_or_init(Arc::default)
    }

    /// The cell's state for reading.
    // Cost: O(1), no allocation.
    #[inline]
    fn peek(&self) -> &Inner {
        match self.0.get() {
            Some(inner) => inner,
            None => &BLANK,
        }
    }

    /// The stable instance id of this method's `Method` object in the class
    /// `owner`, allocated on first use.
    // Cost: O(o), o = classes the method was looked up in (almost always 1).
    pub fn method_object_id(&self, owner: Symbol) -> u64 {
        if let Some(&(_, id)) = self
            .peek()
            .method_object_ids
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner)
            .iter()
            .find(|(o, _)| *o == owner)
        {
            return id;
        }
        let mut ids = self
            .inner()
            .method_object_ids
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        if let Some(&(_, id)) = ids.iter().find(|(o, _)| *o == owner) {
            return id;
        }
        let id = super::next_instance_id();
        ids.push((owner, id));
        id
    }

    /// Mark this as the cell of a parse-time stand-in for a `proto`.
    // Cost: O(1).
    pub fn mark_proto_stand_in(&self) {
        self.inner().proto_stand_in.store(true, Ordering::Release);
    }

    /// Whether this is the cell of a parse-time stand-in for a `proto`.
    // Cost: O(1).
    pub fn is_proto_stand_in(&self) -> bool {
        self.peek().proto_stand_in.load(Ordering::Acquire)
    }

    /// Whether `other` is this routine's cell (a clone of the handle).
    // Cost: O(1).
    pub fn same(&self, other: &Self) -> bool {
        match (self.0.get(), other.0.get()) {
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            // A cell without state was never cloned: it is only itself.
            _ => std::ptr::eq(self, other),
        }
    }

    // Cost: O(1).
    pub fn note_method_family(&self, owner: Symbol, name: Symbol) {
        let _ = self.inner().method_family.set((owner, name));
    }

    /// The cell of the multi family whose first-declared candidate this
    /// routine is, taken from `init` on first use.
    // Cost: O(1) plus `init` on first use.
    pub fn family_cell(&self, init: impl FnOnce() -> RoutineCell) -> RoutineCell {
        self.inner().family.get_or_init(init).clone()
    }

    // Cost: O(1).
    pub fn method_family(&self) -> Option<(Symbol, Symbol)> {
        self.peek().method_family.get().copied()
    }
    /// The roles composed into the routine so far, if any.
    // Cost: O(1); one atomic load when nothing was composed.
    pub fn get(&self) -> Option<Gc<MixinOverrides>> {
        if !self.peek().composed.load(Ordering::Acquire) {
            return None;
        }
        self.peek().overrides.read().ok().and_then(|g| g.clone())
    }

    /// Record `overrides` as the routine's composition.
    // Cost: O(1).
    pub fn set(&self, overrides: Gc<MixinOverrides>) {
        if let Ok(mut slot) = self.inner().overrides.write() {
            *slot = Some(overrides);
        }
        self.inner().composed.store(true, Ordering::Release);
        ANY_COMPOSED.store(true, Ordering::Relaxed);
    }

    /// The compositions layered around [`Self::get`]'s, innermost first.
    // Cost: O(l), l = layers.
    pub fn layers(&self) -> Vec<Gc<MixinOverrides>> {
        if !self.peek().composed.load(Ordering::Acquire) {
            return Vec::new();
        }
        self.peek()
            .layers
            .read()
            .map(|g| g.clone())
            .unwrap_or_default()
    }

    /// Record `layers` as the compositions around the routine's own.
    // Cost: O(l), l = layers.
    pub fn set_layers(&self, layers: Vec<Gc<MixinOverrides>>) {
        if let Ok(mut slot) = self.inner().layers.write() {
            *slot = layers;
        }
    }

    /// Note that the running program is about to mix into this routine.
    // Cost: O(l), l = layers, the first time; else O(1).
    pub fn note_run_time_mixin(&self) {
        if self.peek().declared_composition.get().is_none() {
            let declared = self.get().into_iter().chain(self.layers()).collect();
            let _ = self.inner().declared_composition.set(declared);
        }
    }

    /// Drop what the running program mixed into the routine.
    // Cost: O(l), l = layers.
    pub fn restore_declared_composition(&self) {
        let Some(declared) = self.peek().declared_composition.get() else {
            return;
        };
        let mut declared = declared.iter().cloned();
        let overrides = declared.next();
        self.inner()
            .composed
            .store(overrides.is_some(), Ordering::Release);
        if let Ok(mut slot) = self.inner().overrides.write() {
            *slot = overrides;
        }
        self.set_layers(declared.collect());
    }

    /// `inner` with the routine's composition and its layers around it, or
    /// `None` when nothing was composed.
    // Cost: O(l), l = layers.
    pub fn composed_view(&self, inner: super::Value) -> Option<super::Value> {
        let base = self.get()?;
        let mut view = super::Value::mixin_parts(Arc::new(inner), base);
        for layer in self.layers() {
            view = super::Value::mixin_parts(Arc::new(view), layer);
        }
        Some(view)
    }

    /// Whether any routine in the process has had roles composed into it.
    // Cost: O(1).
    pub fn any_composed() -> bool {
        ANY_COMPOSED.load(Ordering::Relaxed)
    }

    /// The `Signature` bound to the routine's `$!signature`, if any.
    // Cost: O(1).
    pub fn bound_signature(&self) -> Option<super::Value> {
        self.peek().signature.read().ok().and_then(|g| g.clone())
    }

    /// Bind `signature` as the routine's `$!signature`.
    // Cost: O(1).
    pub fn bind_signature(&self, signature: super::Value) {
        if let Ok(mut slot) = self.inner().signature.write() {
            *slot = Some(signature);
        }
    }

    /// The `Signature` object first materialized for the routine, if any.
    // Cost: O(1).
    pub fn signature_object(&self) -> Option<super::Value> {
        self.peek()
            .signature_object
            .read()
            .ok()
            .and_then(|g| g.clone())
    }

    /// Remember `signature` as the routine's `Signature` object, unless one is.
    // Cost: O(1).
    pub fn remember_signature_object(&self, signature: &super::Value) {
        if let Ok(mut slot) = self.inner().signature_object.write()
            && slot.is_none()
        {
            *slot = Some(signature.clone());
        }
    }

    /// The return type object recorded for the routine, if any.
    // Cost: O(1).
    pub fn return_type(&self) -> Option<super::Value> {
        self.peek().return_type.read().ok().and_then(|g| g.clone())
    }

    /// Record the routine's return type object, unless one is recorded.
    // Cost: O(1).
    pub fn note_return_type(&self, ty: super::Value) {
        if let Ok(mut slot) = self.inner().return_type.write()
            && slot.is_none()
        {
            *slot = Some(ty);
        }
    }

    /// The constant value the parameter type spelling `spelling` named in the
    /// declaring scope, if one was recorded.
    // Cost: O(v), v = value-constrained parameters (almost always 0 or 1).
    pub fn value_constraint(&self, spelling: &str) -> Option<super::Value> {
        let constraints = self.peek().value_constraints.read().ok()?;
        constraints
            .iter()
            .find(|(name, _)| name.as_str() == spelling)
            .map(|(_, value)| value.clone())
    }

    /// Record the routine's value-constrained parameter spellings.
    // Cost: O(v), v = `constraints`.
    pub fn note_value_constraints(&self, constraints: Vec<(Symbol, super::Value)>) {
        if let Ok(mut slot) = self.inner().value_constraints.write() {
            *slot = constraints;
        }
    }

    /// Whether any value-constrained parameter spelling was recorded.
    // Cost: O(1).
    pub fn has_value_constraints(&self) -> bool {
        self.peek()
            .value_constraints
            .read()
            .is_ok_and(|constraints| !constraints.is_empty())
    }

    /// The declared operator precedence recorded for the routine, if any.
    // Cost: O(1).
    pub fn op_prec(&self) -> Option<&crate::op_prec::OpPrec> {
        self.peek().op_prec.get()
    }

    /// Record the routine's declared operator precedence (first write wins).
    // Cost: O(1).
    pub fn note_op_prec(&self, prec: crate::op_prec::OpPrec) {
        let _ = self.inner().op_prec.set(prec);
    }

    /// Record the declaration's core traits, read from its `custom_traits`
    /// entries and the two the parser keeps apart (first write wins).
    // Cost: O(t), t = custom traits.
    pub fn note_declared_traits<'a>(
        &self,
        custom_traits: impl Iterator<Item = &'a str>,
        hidden_from_backtrace: bool,
        deprecated: Option<&String>,
    ) {
        use crate::ast::routine_trait::{IMPLEMENTATION_DETAIL, NODAL_MARK, PURE_MARK};
        let mut traits = DeclaredTraits {
            hidden_from_backtrace,
            deprecated: deprecated.cloned(),
            ..DeclaredTraits::default()
        };
        for name in custom_traits {
            traits.pure |= name == PURE_MARK;
            traits.nodal |= name == NODAL_MARK;
            traits.implementation_detail |= name == IMPLEMENTATION_DETAIL;
        }
        if traits != DeclaredTraits::default() {
            self.adopt_declared_traits(&traits);
        }
    }

    /// Record core traits another routine was declared with: a clone's or a
    /// dispatcher's (first write wins).
    // Cost: O(1), plus the clone of a deprecation message.
    pub fn adopt_declared_traits(&self, traits: &DeclaredTraits) {
        let _ = self.inner().declared_traits.set(traits.clone());
    }

    /// The core traits recorded by [`Self::note_declared_traits`].
    // Cost: O(1).
    pub fn declared_traits(&self) -> Option<&DeclaredTraits> {
        self.peek().declared_traits.get()
    }

    /// The name the routine was last renamed to, if it ever was.
    // Cost: O(1); one atomic load for a routine that was never renamed.
    pub fn renamed(&self) -> Option<Symbol> {
        if !self.peek().has_renamed.load(Ordering::Acquire) {
            return None;
        }
        self.peek().renamed.read().ok().and_then(|g| *g)
    }

    /// Record `name` as the routine's name, for every value of the routine.
    // Cost: O(1).
    pub fn rename(&self, name: Symbol) {
        if let Ok(mut slot) = self.inner().renamed.write() {
            *slot = Some(name);
        }
        self.inner().has_renamed.store(true, Ordering::Release);
    }

    /// The state scope id this code object borrows from another, if any.
    // Cost: O(1).
    pub fn shared_state_scope(&self) -> Option<u64> {
        self.peek().shared_state_scope.get().copied()
    }

    /// Run in the state scope `scope` (set once, by `Mu.clone`).
    // Cost: O(1).
    pub fn share_state_scope(&self, scope: u64) {
        let _ = self.inner().shared_state_scope.set(scope);
    }

    /// Whether [`Self::added_dispatchees`] answers any.
    // Cost: O(1).
    pub fn has_added_dispatchees(&self) -> bool {
        self.peek().has_dispatchees.load(Ordering::Acquire)
    }

    /// The candidates `add_dispatchee` added to this dispatcher, in order.
    // Cost: O(1) when none was added; O(k) otherwise, k = added candidates.
    pub fn added_dispatchees(&self) -> Vec<super::Value> {
        if !self.peek().has_dispatchees.load(Ordering::Acquire) {
            return Vec::new();
        }
        self.peek()
            .dispatchees
            .read()
            .map(|g| g.clone())
            .unwrap_or_default()
    }

    /// Add `candidate` to this dispatcher's own candidates.
    // Cost: O(1) amortized.
    pub fn add_dispatchee(&self, candidate: super::Value) {
        if let Ok(mut slot) = self.inner().dispatchees.write() {
            slot.push(candidate);
        }
        self.inner().has_dispatchees.store(true, Ordering::Release);
    }

    /// A stable identity of this routine's cell, for as long as the cell
    /// lives (the address of its shared state).
    // Cost: O(1).
    pub fn key(&self) -> usize {
        Arc::as_ptr(self.inner()) as usize
    }

    /// Whether any routine in the process has ever had a wrapper stored.
    // Cost: O(1).
    pub fn any_wrapped() -> bool {
        ANY_WRAPPED.load(Ordering::Relaxed)
    }

    /// Whether any routine in the process has ever had a wrapper other than a
    /// bound `$!do` body stored: a `.wrap`, or a chain a wrapper edited. A
    /// caller that answers this `false` still has to step aside for a callee
    /// of its own whose cell [`Self::has_wrappers`].
    // Cost: O(1).
    pub fn any_rewrapped() -> bool {
        ANY_REWRAPPED.load(Ordering::Relaxed)
    }

    /// Whether the routine's wrap chain holds an entry.
    // Cost: O(1).
    pub fn has_wrappers(&self) -> bool {
        self.peek().has_wrappers.load(Ordering::Acquire)
    }

    /// Record that a first-class value of this routine was handed out.
    // Cost: O(1), one relaxed load (and a store the first time).
    pub fn note_handed_out(&self) {
        if !self.peek().handed_out.load(Ordering::Relaxed) {
            self.inner().handed_out.store(true, Ordering::Relaxed);
        }
    }

    /// Record that the routine is installed before its declaration runs.
    // Cost: O(1).
    pub fn note_ahead(&self) {
        self.inner().ahead.store(true, Ordering::Relaxed);
    }

    /// Record that the routine is [`Self::note_ahead`] and only stands in for
    /// the one its class body registers.
    // Cost: O(1).
    pub fn note_stand_in(&self) {
        self.note_ahead();
        self.inner().stand_in.store(true, Ordering::Relaxed);
    }

    /// Whether [`Self::note_stand_in`] was called for this very cell.
    // Cost: O(1).
    pub fn is_stand_in(&self) -> bool {
        self.peek().stand_in.load(Ordering::Relaxed)
    }

    /// Whether [`Self::note_ahead`] was called for this very cell.
    // Cost: O(1).
    pub fn is_ahead(&self) -> bool {
        self.peek().ahead.load(Ordering::Relaxed)
    }

    /// Whether the next execution of the routine's declaration makes a clone
    /// with a cell of its own: a run-time wrap sits on this one, a value of
    /// it was handed out that a later wrap could reach (#20889), or no
    /// execution has made one yet ([`Self::note_ahead`]).
    // Cost: O(1).
    pub fn clone_needs_own_cell(&self) -> bool {
        self.has_wrappers() || self.peek().handed_out.load(Ordering::Relaxed) || self.is_ahead()
    }

    /// An owned copy of the routine's wrap chain (innermost first), `None`
    /// when it is empty: a caller runs the wrappers, which may wrap or unwrap
    /// in turn.
    // Cost: O(1) when unwrapped; O(c) otherwise, c = entries of the chain.
    pub fn wrappers(&self) -> Option<Vec<(u64, super::Value)>> {
        if !self.has_wrappers() {
            return None;
        }
        let chain = self
            .peek()
            .wrappers
            .read()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        (!chain.is_empty()).then(|| chain.clone())
    }

    /// Apply `f` to the routine's wrap chain, keeping the "has wrappers" flag
    /// in step with what it leaves.
    // Cost: O(1) plus `f`.
    pub fn edit_wrappers<R>(&self, f: impl FnOnce(&mut Vec<(u64, super::Value)>) -> R) -> R {
        let mut chain = self
            .inner()
            .wrappers
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner);
        let result = f(&mut chain);
        let any = !chain.is_empty();
        *self
            .inner()
            .do_call_target
            .write()
            .unwrap_or_else(std::sync::PoisonError::into_inner) = None;
        self.inner().has_wrappers.store(any, Ordering::Release);
        if any {
            ANY_WRAPPED.store(true, Ordering::Relaxed);
            if chain.iter().any(|(handle, _)| *handle != DO_BODY_HANDLE) {
                ANY_REWRAPPED.store(true, Ordering::Relaxed);
            }
        }
        result
    }

    /// The package whose method table owns this method declaration's cell,
    /// if it is one (ADR-21055 M1).
    // Cost: O(1).
    pub fn method_owner(&self) -> Option<Symbol> {
        self.peek().method_owner.get().copied()
    }

    /// The cell a method table of `owner` keeps for a declaration with this
    /// cell: this one, claimed for `owner` when unclaimed or already
    /// `owner`'s, or a fork owned by `owner` when another package's table
    /// owns it (a role's method composed into a class, ADR-21055 M1).
    // Cost: O(1); O(c) for a fork, c = entries of the wrap chain.
    pub fn for_method_owner(&self, owner: Symbol) -> Self {
        match self.peek().method_owner.get() {
            Some(current) if *current != owner => self.forked_with_owner(Some(owner)),
            Some(_) => self.clone(),
            None => {
                let _ = self.inner().method_owner.set(owner);
                if self.method_owner() == Some(owner) {
                    self.clone()
                } else {
                    // Another thread claimed it first.
                    self.forked_with_owner(Some(owner))
                }
            }
        }
    }

    /// A new, unshared cell starting from this one's composition: what a
    /// Raku-level `.clone` of the routine gets (ADR-11827 §2.3). A clone of a
    /// method stays a method of the same package.
    // Cost: O(c), c = entries of the wrap chain.
    pub fn forked(&self) -> Self {
        self.forked_with_owner(self.method_owner())
    }

    // Cost: O(c), c = entries of the wrap chain.
    fn forked_with_owner(&self, owner: Option<Symbol>) -> Self {
        let fresh = Self::default();
        if let Some(owner) = owner {
            let _ = fresh.inner().method_owner.set(owner);
        }
        // A clone of a candidate is still its family's anchor: rakudo's
        // family proto is one object per declaration, not per scope entry.
        if let Some(family) = self.peek().family.get() {
            let _ = fresh.inner().family.set(family.clone());
        }
        if let Some((owner, name)) = self.method_family() {
            fresh.note_method_family(owner, name);
        }
        if let Some(name) = self.renamed() {
            fresh.rename(name);
        }
        if let Some(overrides) = self.get() {
            fresh.set(overrides);
            fresh.set_layers(self.layers());
        }
        if let Some(declared) = self.peek().declared_composition.get() {
            let _ = fresh.inner().declared_composition.set(declared.clone());
        }
        if let Some(signature) = self.bound_signature() {
            fresh.bind_signature(signature);
        }
        if let Some(ty) = self.return_type() {
            fresh.note_return_type(ty);
        }
        if let Some(prec) = self.op_prec() {
            fresh.note_op_prec(prec.clone());
        }
        if let Some(traits) = self.declared_traits() {
            fresh.adopt_declared_traits(traits);
        }
        if let Ok(constraints) = self.peek().value_constraints.read()
            && !constraints.is_empty()
        {
            fresh.note_value_constraints(constraints.clone());
        }
        // A cloned dispatcher (`.clone.derive_dispatcher`) starts with the
        // original's candidates and grows on its own from there.
        for candidate in self.added_dispatchees() {
            fresh.add_dispatchee(candidate);
        }
        // rakudo's clone keeps the wrappers the routine had at the time of
        // the clone (ADR-20889 §2, W1).
        if let Some(chain) = self.wrappers() {
            fresh.edit_wrappers(|own| *own = chain);
        }
        fresh
    }
}

impl super::SubData {
    /// Whether this code object is a named routine, whose `state` lives in its
    /// registration's scope rather than in the Sub value's own identity
    /// (`Interpreter::sub_state_scope_id`): it has a name and is not a
    /// compiled block standing in for one.
    // Cost: O(1).
    pub fn is_named_routine(&self) -> bool {
        !self.name.as_str().is_empty()
            && !(self.compiled_routine.is_none() && self.compiled_code.is_some())
    }
}

/// `value` taken apart into what its compositions are layered around and the
/// compositions, innermost first: a role mixed in again is a layer of its own
/// (`Sub+{R}+{R}`, #20004).
// Cost: O(l), l = layers.
pub fn peel_mixins(value: &super::Value) -> (Arc<super::Value>, Vec<Gc<MixinOverrides>>) {
    let mut layers = Vec::new();
    let mut core = Arc::new(value.clone());
    while let super::ValueView::Mixin(inner, overrides) = core.view() {
        layers.push(overrides.clone());
        let next = inner.clone();
        core = next;
    }
    layers.reverse();
    (core, layers)
}
