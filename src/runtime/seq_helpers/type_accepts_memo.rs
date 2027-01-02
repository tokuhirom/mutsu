//! `$obj ~~ SomeType` for an instance of a user class, remembered per
//! (class, type) for one registry write generation.
//!
//! Whether an instance of a user class matches a nominal class or role type
//! is decided by the class's MRO and composed roles alone: the instance's
//! attributes play no part. The general check (`type_object_accepts_uncached`)
//! re-derives that answer on every call through the type-matching gauntlet,
//! ~20k instructions for `$obj ~~ R` — Monad's `is-some` / `is-right` and
//! every chain check in its `t/14_concurrent_types.t` are this shape (#17331).
//!
//! The memo is consulted only where the answer cannot depend on anything
//! else:
//!
//! - the receiver is a plain instance whose class decides its type checks: a
//!   class the program declared, a registered class (a runtime mixin such as
//!   AttrX::Mooish's `Attribute+{AttrX::Mooish::Attribute}`), a core catalog
//!   class, or a core meta-object (`.HOW`, `Metamodel::ClassHOW+{R}`)
//!   -- never a Match, a BOOT object or a `BOOTSTRAPATTR` (#17335);
//! - the type is a registered class or role, a core role or catalog class, or
//!   a core metamodel name (`Metamodel::GenericHOW`), named without a smiley
//!   or a parameterization (a parameterized role's pun class, a registered
//!   class of its own, is admitted), and is not a subset (whose `where` reads
//!   the value) or an enum;
//! - where an answer is first computed and stored, the name is not re-bound:
//!   no type capture or package alias resolves it
//!   (`try_resolved_type_capture_name`), and the name is bound in scope to
//!   nothing but that very type object (`type_name_binding`; a constant or
//!   term of the name shadows it). A later hit asks no scope lookup: the
//!   caller holds the type object, evaluated where the program wrote it.
//!
//! A built-in scalar (`Str`, `Int`, `Bool`, ...) checked against a nominal
//! type is remembered the same way, keyed by its built-in type: a plain scalar
//! has no MRO or roles of its own, so for a type whose answer does not read the
//! value (not a native type, `UInt`, a subset or an enum) the built-in type
//! decides it (#17876). SBOM::CycloneDX's `Map` tests every attribute value
//! with `~~ Positional`, `~~ Str:D`, `~~ Enumify`, ...
//!
//! The type object of a nominal type is remembered too, by its name and under
//! check kinds of its own: `Foo` and an instance of `Foo` answer `Foo:D`
//! differently (#15688).
//!
//! Every registry write may change an MRO or a composition, so the table is
//! dropped whenever the registry's write generation moves.

use super::super::*;

pub(crate) use crate::runtime::resolution_caches::MemoCheck;

impl Interpreter {
    /// Whether `left` matches the type object `type_name` (`left ~~ T`,
    /// `nqp::istype($x, T)`). See [`Self::type_object_accepts_uncached`] for
    /// the rules; this front answers a repeat check of a user-class instance
    /// or a built-in scalar against a nominal type from the memo described in
    /// the module docs.
    ///
    /// The caller holds the type OBJECT: its operand was evaluated where it
    /// was written, so a constant or term that shadows the name there would
    /// have been the operand instead, and a lexical type is named by its
    /// storage key. A memo hit therefore needs no scope lookup of the name
    /// (a smartmatch asked one per hit, ~2k instructions, until #21074).
    // Cost: O(1) expected on a memo hit (two hash probes); a miss is the
    // O(d) check, d = MRO length.
    pub(crate) fn type_object_accepts_resolved(&mut self, left: &Value, type_name: Symbol) -> bool {
        if let Some(kind) =
            Self::builtin_scalar_kind(left).or_else(|| Self::builtin_container_kind(left))
        {
            return self.scalar_type_object_accepts(left, kind, type_name);
        }
        if let Some(name) = left.package_symbol() {
            return self.accepts_type_object(left, name, type_name);
        }
        let Some(class) = self.memo_receiver_key(left) else {
            return self.type_object_accepts_uncached(left, type_name);
        };
        let key = (class, type_name, MemoCheck::Accepts);
        if let Some(hit) = self.remembered_type_check(&key) {
            return hit;
        }
        // Every receiver the memo keys is definite, so `T:D` answers as `T`.
        if !self.nominal_memo_type_admitted(type_name, true) {
            return self.type_object_accepts_uncached(left, type_name);
        }
        self.memoized_instance_type_check(key, |vm| {
            vm.type_object_accepts_uncached(left, type_name)
        })
    }

    /// [`Self::type_object_accepts_resolved`] for the type object `left` of
    /// the type `name`. A nominal type's object matches by the type's
    /// registered composition alone, and the name it carries means the same
    /// type in every scope ([`Self::type_object_matches_memo_key`]). The key
    /// keeps the smiley of `type_name`: no type object is a `T:D`.
    /// `Scalar` is no nominal type of the core tables, because a value may be
    /// held in one; a type object is not (AttrX::Mooish asks
    /// `nqp::istype_nd($attribute, Scalar)` of every object it builds).
    // Cost: O(1) expected on a hit (one memo probe); a miss is the full check
    // plus two admission-table probes and one scope lookup.
    fn accepts_type_object(
        &mut self,
        left: &Value,
        name: Symbol,
        type_name: Symbol,
    ) -> bool {
        let key = (name, type_name, MemoCheck::TypeObjectAccepts);
        if let Some(hit) = self.remembered_type_check(&key) {
            return hit;
        }
        if self.nominal_type_admission(name, false).0
            == super::nominal_memo_admission::NominalAdmission::Refused
            || !(self.nominal_memo_type_admitted(type_name, true)
                || type_name == crate::sym!("Scalar") && self.type_name_names_itself("Scalar"))
        {
            return self.type_object_accepts_uncached(left, type_name);
        }
        self.memoized_instance_type_check(key, |vm| {
            vm.type_object_accepts_uncached(left, type_name)
        })
    }

    /// [`Self::type_object_accepts_resolved`] for a built-in scalar of type
    /// `kind` (#17876). A key in the memo was admitted under the current
    /// registry generation, and admission reads only the registry and the
    /// static core tables. A miss also requires the name to mean its own
    /// type where the answer is computed, as the instance memo's admission
    /// does.
    // Cost: O(1) expected on a hit (one memo probe); a miss is the full check
    // plus one capture lookup and one scope lookup of the name.
    fn scalar_type_object_accepts(&mut self, left: &Value, kind: Symbol, type_name: Symbol) -> bool {
        let ty = type_name.as_str();
        let base = ty.strip_suffix(":D").unwrap_or(ty);
        if !scalar_memo_name_shape(base) {
            return self.type_object_accepts_uncached(left, type_name);
        }
        // A user class may be named like a built-in (`class Str`), so a
        // scalar's answer lives under its own check kind.
        let key = (kind, type_name, MemoCheck::ScalarAccepts);
        if let Some(hit) = self.remembered_type_check(&key) {
            return hit;
        }
        if !(self.types.scalar_memo_type_admissible(base) && self.type_name_names_itself(base)) {
            return self.type_object_accepts_uncached(left, type_name);
        }
        self.memoized_instance_type_check(key, |vm| {
            vm.type_object_accepts_uncached(left, type_name)
        })
    }

    /// The answer for the built-in scalar or plain built-in container `left`
    /// ([`Self::builtin_container_kind`]) matched against the type object
    /// `type_name` that [`Self::remember_scalar_type_match`] stored:
    /// the smartmatch type lane gives it without running the smartmatch
    /// protocol, whose generic checks cost ~3k instructions per
    /// `$str ~~ Positional` ahead of the same memo probe (#17876).
    // Cost: O(1) expected: one memo probe.
    pub(crate) fn remembered_scalar_type_match(&self, left: &Value, type_name: Symbol) -> Option<bool> {
        let kind = Self::builtin_scalar_kind(left).or_else(|| Self::builtin_container_kind(left))?;
        self.remembered_type_check(&(kind, type_name, MemoCheck::ScalarSmartmatch))
    }

    /// After a full smartmatch of the built-in scalar `left` against the type
    /// object `type_name`, mark its memoized answer as one the type lane may
    /// give up front, when nothing in the smartmatch protocol answers before
    /// the type check: the type is not a class or role the program registered
    /// (whose type object may carry a user `ACCEPTS`, #17594). The memo
    /// admits no subset, enum or native type in the first place. A plain
    /// built-in container is marked the same way, when the protocol's nominal
    /// type arm is what answered `matched` for it (the arm's witness): more of
    /// the arms before that one take a list or a hash. A registry write (an
    /// `augment`, a new class) drops the mark with the memo.
    // Cost: O(1) expected: one memo probe and two registry probes.
    pub(crate) fn remember_scalar_type_match(
        &mut self,
        left: &Value,
        type_name: Symbol,
        matched: bool,
    ) {
        let kind = match Self::builtin_scalar_kind(left) {
            Some(kind) => kind,
            None => match Self::builtin_container_kind(left) {
                Some(kind)
                    if self.caches.type_lane_witness.take() == Some((type_name, matched))
                        && self.types.class_type_checks.is_empty() =>
                {
                    kind
                }
                _ => return,
            },
        };
        let Some(hit) = self.remembered_type_check(&(kind, type_name, MemoCheck::ScalarAccepts))
        else {
            return;
        };
        {
            let registry = self.types.registry();
            let ty = type_name.as_str();
            if registry.classes.contains_key(ty) || registry.roles.contains_key(ty) {
                return;
            }
        }
        // `remembered_type_check` answered, so the memo is this generation's.
        self.caches
            .instance_type_accepts
            .1
            .insert((kind, type_name, MemoCheck::ScalarSmartmatch), hit);
    }

    /// What [`Self::type_matches_keyed`] would answer for `value` from the
    /// memo alone, or `None` when it would run any other row first (a
    /// `Mu`/`Any` constraint, a non-instance against an instance-only key, a
    /// class with a configured type check) or the memo holds no answer. Reads
    /// no scope and writes nothing, so a caller running outside the scope the
    /// key was resolved in may trust it (ADR-22584 §2.4).
    // Cost: O(1) expected: the receiver key and one memo probe.
    pub(crate) fn remembered_keyed_match(
        &self,
        constraint: &str,
        value: &Value,
        (ty, instance_only): (Symbol, bool),
    ) -> Option<bool> {
        if matches!(constraint, "Mu" | "Any")
            || (instance_only && !matches!(value.view(), ValueView::Instance { .. }))
            || !self.types.class_type_checks.is_empty()
        {
            return None;
        }
        let class = self.memo_receiver_key(value)?;
        self.remembered_type_check(&(class, ty, MemoCheck::Matches))
    }

    /// Whether the memo holds a `True` for the type object `value` against
    /// the type `ty` ([`Self::type_object_matches_memo_key`]). Reads no scope,
    /// like [`Self::remembered_keyed_match`].
    // Cost: O(1) expected.
    pub(crate) fn remembered_type_object_match(
        &self,
        value: &Value,
        (ty, instance_only): (Symbol, bool),
    ) -> bool {
        let ValueView::Package(name) = value.view() else {
            return false;
        };
        !instance_only
            && self.types.class_type_checks.is_empty()
            && self.remembered_type_check(&(name, ty, MemoCheck::TypeObjectMatches)) == Some(true)
    }

    /// The memo's answer for `key` under the current registry generation.
    // Cost: O(1) expected.
    pub(crate) fn remembered_type_check(&self, key: &(Symbol, Symbol, MemoCheck)) -> Option<bool> {
        let memo = &self.caches.instance_type_accepts;
        if memo.0 != self.types.registry_write_generation() {
            return None;
        }
        memo.1.get(key).copied()
    }

    /// The memo key for `type_matches_value(constraint, value)` (a parameter,
    /// return or assignment type check), or `None` when the answer may depend
    /// on more than the instance's class and the type. A `:D` smiley is
    /// admitted: an instance is always definite.
    // Cost: O(1) expected: the receiver key, one intern, one admission-table
    // probe and one scope lookup of the name.
    pub(crate) fn type_matches_memo_key(
        &mut self,
        value: &Value,
        constraint: &str,
    ) -> Option<(Symbol, Symbol, MemoCheck)> {
        let class = self.memo_receiver_key(value)?;
        let ty = Symbol::intern(constraint);
        if self.nominal_memo_type_admitted(ty, true) {
            return Some((class, ty, MemoCheck::Matches));
        }
        // A parameterization keys by the types its names mean here.
        if !matches!(value.view(), ValueView::Instance { .. }) {
            return None;
        }
        let ty = self.parameterized_memo_type_key(ty)?;
        Some((class, ty, MemoCheck::Matches))
    }

    /// The type half of the memo key for a routine's resolved return type
    /// `spec`, read in the routine's own scope once per registry generation
    /// (ADR-21102 §2.3), and whether it applies only to a plain instance (a
    /// parameterization, as [`Self::type_matches_memo_key`] admits it).
    /// `None` when the memo refuses the spec.
    // Cost: as `type_matches_memo_key`'s type half.
    pub(crate) fn declared_type_memo_key(&mut self, spec: &str) -> Option<(Symbol, bool)> {
        let ty = Symbol::intern(spec);
        if self.nominal_memo_type_admitted(ty, true) {
            return Some((ty, false));
        }
        self.parameterized_memo_type_key(ty).map(|key| (key, true))
    }

    /// [`Self::type_matches_value_checked`] for a routine's return check with
    /// the memo key's type half `memo` computed ahead
    /// ([`Self::declared_type_memo_key`]): the scope reads that
    /// `type_matches_memo_key` would repeat on every call are skipped. A
    /// receiver the memo does not admit takes the ordinary check.
    // Cost: O(1) expected on a memo hit; else as `type_matches_value_checked`.
    pub(crate) fn type_matches_keyed(
        &mut self,
        constraint: &str,
        value: &Value,
        memo: (Symbol, bool),
    ) -> Result<bool, RuntimeError> {
        let (ty, instance_only) = memo;
        // A non-parameterized memo type is the constraint's own symbol, which
        // the ordinary check below then need not intern again.
        let constraint_sym = (!instance_only && ty.as_str() == constraint).then_some(ty);
        // The rows `type_matches_value_why` answers before its memo.
        if matches!(constraint, "Mu" | "Any")
            || (instance_only && !matches!(value.view(), ValueView::Instance { .. }))
        {
            return self.type_matches_value_checked_for(constraint, constraint_sym, value);
        }
        if let Some(answer) = self.configured_class_type_check(constraint, value) {
            return Ok(answer);
        }
        let Some(class) = self.memo_receiver_key(value) else {
            return self.type_matches_value_checked_for(constraint, constraint_sym, value);
        };
        let mut why = None;
        let matched = self.memoized_instance_type_check((class, ty, MemoCheck::Matches), |vm| {
            vm.type_matches_value_why_uncached(constraint, value, &mut why)
        });
        match why {
            Some(e) if !matched => Err(*e),
            _ => Ok(matched),
        }
    }

    /// Whether `value` is an instance of a user class, or a type object,
    /// whose MRO reaches the core `Any`, memoized per class (per type) for one
    /// registry write generation. `false` also when the memo does not apply
    /// (another kind of value, or the program declares its own `Any`); the
    /// caller then takes the full check.
    // Cost: O(1) expected on a hit; the core `Any` check on a miss.
    pub(crate) fn instance_matches_core_any(&mut self, value: &Value) -> bool {
        if self.types.user_declared_classes.contains("Any") {
            return false;
        }
        // A type object's answer reads only the type it names and the
        // registry: the untyped parameter of every routine checks it on each
        // call that hands one over (Monad's `some-type(Mu \M, ...)` callers,
        // #17376).
        let key = match self.memo_receiver_key(value) {
            Some(receiver) => (receiver, crate::symbol::wk::any(), MemoCheck::CoreAny),
            None => match value.view() {
                ValueView::Package(name) => {
                    (name, crate::symbol::wk::any(), MemoCheck::CoreAnyTypeObject)
                }
                _ => return false,
            },
        };
        self.memoized_instance_type_check(key, |vm| {
            vm.type_matches_value_why_core("Any", value, &mut None)
        })
    }

    /// Answer `key` from the memo, or run `check` and remember its answer
    /// under the registry generation it was computed for.
    // Cost: O(1) expected on a hit; `check` on a miss.
    pub(crate) fn memoized_instance_type_check(
        &mut self,
        key: (Symbol, Symbol, MemoCheck),
        check: impl FnOnce(&mut Self) -> bool,
    ) -> bool {
        let generation = self.types.registry_write_generation();
        let memo = &mut self.caches.instance_type_accepts;
        if memo.0 != generation {
            memo.1.clear();
            memo.0 = generation;
        }
        if let Some(&hit) = memo.1.get(&key) {
            return hit;
        }
        let answer = check(self);
        // The check may have written the registry (a published mixin class
        // adopted on this thread): remember it only under the generation the
        // answer was computed for.
        if self.types.registry_write_generation() == generation {
            self.caches.instance_type_accepts.1.insert(key, answer);
        }
        answer
    }

    /// Whether the type spelled `ty` may key the memo here: its
    /// registry-and-core-tables half from the admission table
    /// (`nominal_memo_admission.rs`), then whether the name means its own
    /// type in the running scope.
    // Cost: O(1) expected: one admission-table probe and one scope lookup.
    pub(super) fn nominal_memo_type_admitted(&mut self, ty: Symbol, allow_definite: bool) -> bool {
        use super::nominal_memo_admission::NominalAdmission;
        let (admission, base_sym) = self.nominal_type_admission(ty, allow_definite);
        if admission == NominalAdmission::Refused {
            return false;
        }
        self.admitted_type_names_itself(
            base_sym.as_str(),
            base_sym,
            admission == NominalAdmission::Registered,
        )
    }

    /// The memo's receiver key for `left`: the class of an instance whose
    /// class decides its type checks (`memo_receiver_class`), or, for such
    /// an instance with roles mixed in (`$obj does R`, the shape of a `.HOW`
    /// or an `Attribute` a trait composed a role into), a key naming the
    /// class and every marker of the composition. A mixin's check reads only
    /// those: its inner value's type and its override keys (role markers,
    /// allomorph and value-mixin markers). Parameterized constraints, which
    /// also read the role type arguments, are not admitted by the callers. A
    /// `Capture` is keyed by its kind alone. `None` for any other value.
    // Cost: O(1) for an instance; O(k log k) for a mixin, k = its markers
    // (sorted and interned into one key).
    pub(super) fn memo_receiver_key(&self, left: &Value) -> Option<Symbol> {
        // A plain instance, the common receiver, reads its class from the
        // header (ADR-22594); a lazy Match keys nothing.
        if let Some(class_name) = left.plain_instance_class() {
            return self.memo_receiver_class(left, class_name).then_some(class_name);
        }
        // Scalars and aggregates key nothing (the `_` arm): from the tag.
        if left.is_lazy_match_value()
            || left.is_scalar_leaf()
            || left.is_array_view_value()
            || left.is_hash_view_value()
        {
            return None;
        }
        match left.view() {
            ValueView::Instance { class_name, .. } => {
                self.memo_receiver_class(left, class_name).then_some(class_name)
            }
            ValueView::Mixin(inner, mixins) => {
                let ValueView::Instance { class_name, .. } = inner.view() else {
                    return None;
                };
                if !self.memo_receiver_class(inner, class_name) {
                    return None;
                }
                let mut markers: Vec<&str> = mixins.keys().map(String::as_str).collect();
                markers.sort_unstable();
                let mut key = String::with_capacity(
                    16 + class_name.as_str().len() + markers.iter().map(|m| m.len() + 1).sum::<usize>(),
                );
                // `\u{1}` never occurs in a class name, so a composite key
                // cannot collide with a plain instance's class.
                key.push_str("\u{1}mixin\u{1}");
                key.push_str(class_name.as_str());
                for marker in markers {
                    key.push('\u{1}');
                    key.push_str(marker);
                }
                Some(Symbol::intern(&key))
            }
            // A Capture's checks read only its kind: it is always concrete,
            // and the roles it does are the class's (`Capture:D $params` on
            // AttrX::Mooish's `store-with-cb` / `invoke-opt`, #17335).
            ValueView::Capture { .. } => {
                static CAPTURE_KEY: std::sync::OnceLock<Symbol> = std::sync::OnceLock::new();
                Some(*CAPTURE_KEY.get_or_init(|| Symbol::intern("\u{1}view\u{1}Capture")))
            }
            _ => None,
        }
    }

    /// Whether an instance of `class` (the value `left`) has a type-check
    /// answer decided by its class alone, so the memo may key it by the
    /// class: a class the program declared, a registered class (a runtime
    /// mixin such as `Attribute+{R}`), a core catalog class, or a core meta
    /// object (`Metamodel::ClassHOW+{R}`, a `.HOW`). A Match (whose
    /// checks read its cursor), a BOOT object or `IterationBuffer` view (which
    /// smartmatch only their own `BOOT*` type) and a `BOOTSTRAPATTR` (an
    /// `Attribute` whose identity is in its attributes) keep the full check.
    // Cost: O(1) expected: a few hash probes and one attribute-map probe.
    pub(super) fn memo_receiver_class(&self, left: &Value, class: Symbol) -> bool {
        if left.is_iteration_buffer_view()
            || crate::runtime::boot_collection::is_boot_collection_invocant(left)
        {
            return false;
        }
        // A Match (by class or by its cursor marker) and a `BOOTSTRAPATTR`
        // are told apart by the attributes: one read of the map answers both.
        match left.as_instance() {
            Some(crate::value::InstancePeek { class_name, attributes, .. }) => {
                if class_name == crate::sym!("Match") {
                    return false;
                }
                let map = attributes.as_map();
                if map.contains_key(crate::value::match_view::cursor_match_marker())
                    || map
                        .get(crate::symbol::wk::bootstrapattr_marker())
                        .is_some_and(Value::truthy)
                {
                    return false;
                }
            }
            _ => {
                if left.is_match_instance()
                    || crate::runtime::attribute_identity::is_bootstrapattr(left)
                {
                    return false;
                }
            }
        }
        let name = class.as_str();
        self.types.user_declared_classes.contains(name)
            || self.types.registry().classes.contains_key(name)
            || crate::builtin_types::catalog::builtin_type_info(name).is_some()
            || is_core_meta_object_class(name)
    }



    /// The built-in type of a plain scalar receiver whose nominal type checks
    /// the memo may answer, else `None` (#17876). A plain scalar has no MRO or
    /// roles of its own: whether it matches a nominal class or role is decided
    /// by its built-in type alone.
    // Cost: O(1).
    pub(crate) fn builtin_scalar_kind(left: &Value) -> Option<Symbol> {
        left.builtin_scalar_type()
    }



    /// Whether the type name `ty` means that very type here: no type capture
    /// or package alias resolves it, and the name is bound in scope to
    /// nothing but its own type object (a lexical type declaration binds its
    /// name to its type object; a constant or term of the name shadows it).
    // Cost: one capture lookup and one scope lookup of the name.
    fn type_name_names_itself(&self, ty: &str) -> bool {
        if self.try_resolved_type_capture_name(ty).is_some() {
            return false;
        }
        match self.type_name_binding(ty) {
            None => true,
            Some(bound) => matches!(bound.view(), ValueView::Package(p) if p.as_str() == ty),
        }
    }
}

/// Whether `name` is the class of a core meta-object (`.HOW`):
/// `Metamodel::ClassHOW`, or one with roles mixed in
/// (`Metamodel::ClassHOW+{AttrX::Mooish::ClassHOW}`).
// Cost: O(n) in the name's length plus a binary search of the core names.
fn is_core_meta_object_class(name: &str) -> bool {
    let base = name.split_once("+{").map_or(name, |(base, _)| base);
    base.strip_prefix("Metamodel::")
        .is_some_and(|bare| bare.ends_with("HOW") && crate::value::is_core_metamodel_name(bare))
}

/// Whether `ty` names a core nominal type whose answer for an instance
/// is decided by the instance's class: a core role, a core catalog class
/// or a core metamodel name (`Metamodel::GenericHOW`). Never a native
/// type, `UInt`/`NativeInt` (value-dependent subsets) or a spelling with
/// a smiley, parameterization or lexical-site suffix.
// Cost: O(n) in the name's length plus a few table lookups.
pub(super) fn memo_core_nominal_type(ty: &str) -> bool {
    if !ty.starts_with(|c: char| c.is_ascii_uppercase())
        || matches!(ty, "UInt" | "NativeInt")
        || ty.contains(['[', '(', '\0', ' '])
    {
        return false;
    }
    crate::runtime::types::is_builtin_role_name(ty)
        || crate::builtin_types::catalog::builtin_type_info(ty).is_some()
        || ty
            .strip_prefix("Metamodel::")
            .is_some_and(crate::value::is_core_metamodel_name)
}

/// Whether the spelling `base` (a type name with any `:D` removed) can
/// name a type the scalar memo admits: not a native type (`int8`, `uint`,
/// `num32`, `str`, ... -- all spelled lowercase), not `UInt`, and not a
/// smiley or parameterization. A package-qualified name (`A::B`) and a
/// lexical type's site key (`AttrProxy\0<id>`, what a `my class` in a
/// role body is checked under) are admitted: the type side is then
/// decided by `scalar_memo_type_admissible`, which wants a registered
/// class or role for them. A `:D` smiley is admitted by the caller (a
/// scalar is definite) and kept in the key.
// Cost: O(n) in the name's length.
fn scalar_memo_name_shape(base: &str) -> bool {
    base.starts_with(|c: char| c.is_ascii_uppercase())
        && base != "UInt"
        && !base.contains('[')
        && !has_lone_colon(base)
}

/// Whether `name` has a `:` that is not part of a `::` package separator (a
/// smiley such as `:U`, or an adverb such as `:ver<1>`).
// Cost: O(n) in the name's length.
fn has_lone_colon(name: &str) -> bool {
    let bytes = name.as_bytes();
    let mut i = 0;
    while i < bytes.len() {
        if bytes[i] == b':' {
            if bytes.get(i + 1) == Some(&b':') {
                i += 2;
                continue;
            }
            return true;
        }
        i += 1;
    }
    false
}

impl crate::runtime::type_state::TypeState {
    /// Whether the registry and the core tables make `base` a nominal type
    /// whose answer for a built-in scalar reads nothing but the scalar's
    /// type: a core role, a core class of the catalog, or a registered class
    /// or role -- never a subset or an enum. Stable for one registry write
    /// generation.
    // Cost: up to six hash probes.
    fn scalar_memo_type_admissible(&self, base: &str) -> bool {
        let registry = self.registry();
        if registry.subsets.contains_key(base) || registry.enum_types.contains_key(base) {
            return false;
        }
        registry.classes.contains_key(base)
            || registry.roles.contains_key(base)
            || crate::runtime::types::is_builtin_role_name(base)
            || crate::builtin_types::catalog::builtin_type_info(base).is_some()
    }
}
