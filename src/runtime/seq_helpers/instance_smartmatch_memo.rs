//! `$obj ~~ T` for an instance against a nominal type, answered by the `~~`
//! type lane from the type-check memo without running the smartmatch
//! protocol.
//!
//! The protocol (`eval_smartmatch_with_junctions_ex` down to
//! `smart_match_inner`) walks ~20 arms before it reaches the nominal type
//! test, ~4.4k instructions per match even when that test is a memo hit.
//! Find-clusters' `euclidean-distance` does five such matches per call
//! (`$v ~~ Positional:D`, `$v ~~ CArray[num64]`, #21074).
//!
//! The lane gives the memo's answer up front only for a pair whose last full
//! match was answered by the protocol's nominal type arm itself (the arm
//! leaves a witness, `caches.type_lane_witness`), and only when no earlier arm
//! could answer for any instance of the class:
//!
//! - the type is admitted by the type-check memo (a nominal class or role,
//!   not a subset, an enum or a type capture) and the memo holds this very
//!   answer for the class;
//! - the type object has no user `ACCEPTS` (a class method, or a role method
//!   an enum composes), which an earlier arm would call instead;
//! - no class carries a configured `type_check`.
//!
//! A type object on the left (`$type ~~ Positional`) is answered the same way,
//! keyed by the type it names.
//!
//! The mark lives in the same table as the memo, so a registry write (an
//! `augment` that adds `ACCEPTS`, a new class) drops it.

use super::super::*;
use crate::runtime::resolution_caches::MemoCheck;

impl Interpreter {
    /// The remembered answer for the instance `left` matched against the
    /// type object `type_name`, when [`Self::remember_instance_type_match`]
    /// marked the pair.
    // Cost: O(1) expected for a plain instance: the receiver key and one
    // memo probe; a mixin receiver builds its key (see `memo_receiver_key`).
    pub(crate) fn remembered_instance_type_match(
        &self,
        left: &Value,
        type_name: Symbol,
    ) -> Option<bool> {
        if !self.types.class_type_checks.is_empty() {
            return None;
        }
        if let Some(name) = left.package_symbol() {
            return self.remembered_type_check(&(name, type_name, MemoCheck::TypeObjectSmartmatch));
        }
        let class = self.memo_receiver_key(left)?;
        self.remembered_type_check(&(class, type_name, MemoCheck::InstanceSmartmatch))
    }

    /// `$obj ~~ C[T]` where `$obj` is an instance of the very class the mixin
    /// type object `right` creates its instances as (`CArray[num64].new`):
    /// `Some(true)`, the answer of the protocol's arm for that shape, when no
    /// earlier arm can answer (the type composes no `ACCEPTS`). `None`
    /// otherwise.
    // Cost: O(1): a header read, a generation read and a word compare when
    // the pair is the one judged last; else also the composition's `ACCEPTS`
    // probe and `mixin_class_of_type_object`'s word cache.
    pub(crate) fn instance_of_own_mixin_type(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Option<bool> {
        if !right.is_mixin_value() {
            return None;
        }
        let class = left.plain_instance_class()?;
        // The verdict reads the class name and the registry's roles alone.
        let generation = self.types.registry_decl_generation();
        if let Some((seen_class, seen, at, verdict)) = &self.caches.own_mixin_type
            && *seen_class == class
            && *at == generation
            && seen.nanbox_bits() == right.nanbox_bits()
        {
            return *verdict;
        }
        let verdict = self.own_mixin_type_verdict(class, right);
        self.caches.own_mixin_type = Some((class, right.clone(), generation, verdict));
        verdict
    }

    // Cost: O(1) expected: the composition's `ACCEPTS` probe and
    // `mixin_class_of_type_object`'s word cache.
    fn own_mixin_type_verdict(&self, class: Symbol, right: &Value) -> Option<bool> {
        if !class.as_str().contains("+{") || self.types.mixin_composes_method(right, "ACCEPTS") {
            return None;
        }
        let made = self.types.mixin_class_of_type_object(right)?;
        (made == class.as_str()).then_some(true)
    }

    /// `@list ~~ C` / `@list ~~ C[T]` for a built-in `Array` or `List` value
    /// against a class the program (or a module) registered: `Some(false)`.
    /// A built-in list is an instance of no registered class (a subclass of
    /// `Array` makes instances of its own, which are not built-in lists), so
    /// the protocol's nominal arm answers `False`, and no earlier arm can
    /// answer otherwise when the class and its mixin composition carry no
    /// `ACCEPTS` and no class configures a `type_check`. `None` for anything
    /// else (a role, a core class, a subset or an enum).
    // Cost: O(1): a generation read and a word compare when `right` is the
    // type judged last; else tag reads, four registry probes and the
    // `ACCEPTS` lookups on the class (and on the mixin composition for `C[T]`).
    pub(crate) fn builtin_list_against_user_class(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Option<bool> {
        left.as_array()?;
        // An `IterationBuffer` reads as a list here but is an instance of
        // its registered class.
        if left.is_iteration_buffer_view() {
            return None;
        }
        if !self.types.class_type_checks.is_empty() {
            return None;
        }
        // The verdict reads the registry alone (classes, roles, subsets,
        // enums, declared methods), never the routine tables.
        let generation = self.types.registry_decl_generation();
        if let Some((seen, at, verdict)) = &self.caches.list_vs_user_class
            && *at == generation
            && seen.nanbox_bits() == right.nanbox_bits()
        {
            return *verdict;
        }
        let verdict = self.list_against_user_class_verdict(right);
        self.caches.list_vs_user_class = Some((right.clone(), generation, verdict));
        verdict
    }

    /// [`Self::builtin_list_against_user_class`]'s verdict for the type
    /// object `right`, unremembered.
    // Cost: O(1) expected: as above.
    fn list_against_user_class_verdict(&mut self, right: &Value) -> Option<bool> {
        let (sym, mixin) = match right.package_symbol() {
            Some(sym) => (sym, false),
            None if right.is_mixin_value() => {
                let (inner, _) = crate::value::peel_mixins(right);
                (inner.package_symbol()?, true)
            }
            None => return None,
        };
        let name = sym.as_str();
        let base = name
            .strip_suffix(":D")
            .or_else(|| name.strip_suffix(":U"))
            .unwrap_or(name);
        if Self::is_builtin_type(base) {
            return None;
        }
        {
            let registry = self.types.registry();
            if !registry.classes.contains_key(base)
                || registry.roles.contains_key(base)
                || registry.subsets.contains_key(base)
                || registry.enum_types.contains_key(base)
            {
                return None;
            }
        }
        if self.has_user_method_of(Symbol::intern(base), crate::symbol::wk::accepts_method())
            || (mixin && self.types.mixin_composes_method(right, "ACCEPTS"))
        {
            return None;
        }
        Some(false)
    }

    /// Clear the witness the protocol's nominal type arm leaves, before the
    /// lane runs a full match it may want to remember.
    // Cost: O(1).
    pub(crate) fn arm_type_lane_witness(&mut self) {
        self.caches.type_lane_witness = None;
    }

    /// Called by the protocol's nominal type arm: it answered `matched` for
    /// `left` against `type_name`.
    // Cost: O(1).
    pub(crate) fn note_type_lane_witness(&mut self, left: &Value, type_name: Symbol, matched: bool) {
        if left.plain_instance_class().is_some()
            || left.package_symbol().is_some()
            || left.is_mixin_value()
            || left.is_array_view_value()
            || left.is_hash_view_value()
        {
            self.caches.type_lane_witness = Some((type_name, matched));
        }
    }

    /// After a full match of `left` against the type object `right` (named
    /// `type_name`) that answered `matched`, mark the pair for
    /// [`Self::remembered_instance_type_match`] when the conditions in the
    /// module docs hold.
    // Cost: O(1) expected: the receiver key, two memo probes and two method
    // lookups on the type.
    pub(crate) fn remember_instance_type_match(
        &mut self,
        left: &Value,
        right: &Value,
        type_name: Symbol,
        matched: bool,
    ) {
        if self.caches.type_lane_witness.take() != Some((type_name, matched))
            || !self.types.class_type_checks.is_empty()
        {
            return;
        }
        let (class, asked, mark) = match left.package_symbol() {
            Some(name) => (
                name,
                MemoCheck::TypeObjectAccepts,
                MemoCheck::TypeObjectSmartmatch,
            ),
            None => match self.memo_receiver_key(left) {
                Some(class) => (class, MemoCheck::Accepts, MemoCheck::InstanceSmartmatch),
                None => return,
            },
        };
        if self.remembered_type_check(&(class, type_name, asked)) != Some(matched) {
            return;
        }
        let base = type_name.as_str();
        let base = Symbol::intern(base.strip_suffix(":D").unwrap_or(base));
        if self.has_user_method_of(base, crate::symbol::wk::accepts_method())
            || self.types.enum_composes_role_method(right, "ACCEPTS")
        {
            return;
        }
        // `remembered_type_check` answered, so the table is this generation's.
        self.caches
            .instance_type_accepts
            .1
            .insert((class, type_name, mark), matched);
    }
}
