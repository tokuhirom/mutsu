//! A typed `%`/`@` attribute's element check, resolved where the class is
//! declared (ADR-21102 Amendment 1, #22885).
//!
//! `has Node %.children` checks every element a store puts into the
//! attribute. The constraint's name means what the scope that declares the
//! class binds it to, as on rakudo, so the class composition records that
//! meaning once ([`Interpreter::record_attr_elem_type_storage`]): a lexical
//! type's storage name (`Node\0<id>`, ADR-0047) or a package or core type's
//! own name. A store then computes the instance type-check memo's key from
//! that record once per registry generation and checks each element with one
//! memo probe, instead of re-reading the storing scope for the name on every
//! store. Only a memo miss runs the full check, and it records its answer only
//! where the running scope gives the name the same meaning, so a scope that
//! shadows the name cannot poison the shared memo.

use super::*;

/// The memo key of an attribute's element type: the recorded type symbol and
/// the type half of the instance memo's key ([`Interpreter::type_matches_keyed`]).
#[derive(Clone, Copy, Debug)]
pub(crate) struct AttrElemKey {
    storage: Symbol,
    key: (Symbol, bool),
}

/// Whether the constraint spelling a store reads, `constraint`, is the
/// recorded type `storage` or the bare spelling of that lexical type's storage
/// name (`Node` for `Node\0<id>`).
// Cost: O(n), n = bytes of the spelling.
fn names_storage(constraint: &str, storage: Symbol) -> bool {
    let text = storage.as_str();
    text == constraint
        || text
            .split_once('\0')
            .is_some_and(|(bare, _)| bare == constraint)
}

/// Whether `spelling` is a plain nominal name: identifier segments joined by
/// `::`, the last one optionally carrying a lexical storage suffix
/// (`Node\0<id>`). A parameterization, a smiley or a coercion keeps the
/// per-store check.
// Cost: O(n), n = bytes of the spelling.
fn plain_nominal(spelling: &str) -> bool {
    let name = spelling.split_once('\0').map_or(spelling, |(name, _)| name);
    let bytes = name.as_bytes();
    // Each segment starts with a letter or `_`; segments are joined by
    // exactly two colons.
    let mut at_segment_start = true;
    let mut i = 0;
    while i < bytes.len() {
        let b = bytes[i];
        if b == b':' {
            if at_segment_start || bytes.get(i + 1) != Some(&b':') {
                return false;
            }
            at_segment_start = true;
            i += 2;
            continue;
        }
        let ok = if at_segment_start {
            b.is_ascii_alphabetic() || b == b'_'
        } else {
            b.is_ascii_alphanumeric() || matches!(b, b'_' | b'-' | b'\'')
        };
        if !ok {
            return false;
        }
        at_segment_start = false;
        i += 1;
    }
    !at_segment_start
}

impl Interpreter {
    /// Record, while `class` is composed in its declaring scope, the type the
    /// element type `constraint` of its typed `sigil` attribute `attr` (the
    /// bare name) names there. `constraint` is the spelling the attribute
    /// stores, a lexical type already replaced by its storage name. Nothing
    /// is recorded for an object hash, a spelling that is not a plain nominal
    /// name, or a name the scope binds to something else (a type capture, a
    /// constant, a term, an alias).
    // Cost: O(n) in the spelling's length plus one scope lookup of the name.
    pub(crate) fn record_attr_elem_type_storage(
        &mut self,
        class: &str,
        attr: &str,
        sigil: char,
        constraint: &str,
    ) {
        if !matches!(sigil, '%' | '@') || !plain_nominal(constraint) {
            return;
        }
        if matches!(constraint, "Mu" | "Any") {
            return;
        }
        let sym = Symbol::intern(constraint);
        let storage = if constraint.contains('\0') {
            Some(sym)
        } else if let Some(storage) = self.lexical_type_binding_storage(sym) {
            Some(storage)
        } else {
            let registered = self.types.registry().classes.contains_key(constraint)
                || self.types.registry().roles.contains_key(constraint);
            self.admitted_type_names_itself(constraint, sym, registered)
                .then_some(sym)
        };
        if let Some(storage) = storage {
            self.types
                .registry_mut()
                .attr_elem_type_storage
                .insert(class, attr, storage);
        }
    }

    /// The storage name (`Node\0<id>`, ADR-0047) of the lexical type the
    /// running scope binds the bare spelling `name` to. Unlike
    /// [`Self::bound_lexical_type_storage_sym`] it does not need the type to be
    /// registered yet: a class's attribute that names the class itself (`my
    /// class Node { has Node %.children }`) is recorded while the class is
    /// still being composed.
    // Cost: O(1) expected, one env walk of the type-only key.
    pub(crate) fn lexical_type_binding_storage(&self, name: Symbol) -> Option<Symbol> {
        if !crate::symbol::may_have_lexical_storage(name) || crate::qualified::is_qualified(name) {
            return None;
        }
        let bound = self
            .env()
            .get_lexical_type_binding(crate::term_names::lexical_type_key_sym(name), name)?;
        let ValueView::Package(storage) = bound.view() else {
            return None;
        };
        let (text, bare) = (storage.as_str(), name.as_str());
        (text.len() > bare.len() && text.starts_with(bare) && text.as_bytes()[bare.len()] == 0)
            .then_some(storage)
    }

    /// The element type key of `class`'s attribute `attr` (bare name) whose
    /// element constraint the store reads as `constraint`, from the record of
    /// the class that declares it; `None` when there is none, it names
    /// another spelling, or the memo does not admit the type.
    // Cost: O(1) expected on a hit; on a miss O(d) in the class's MRO depth
    // plus one admission lookup.
    fn attr_elem_key(&mut self, class: Symbol, attr: &str, constraint: &str) -> Option<AttrElemKey> {
        let generation = self.types.registry_write_generation();
        let attr_sym = Symbol::intern(attr);
        if let Some(&(stamp, entry)) = self.caches.attr_elem_type_keys.get(&(class, attr_sym))
            && stamp == generation
        {
            return entry.filter(|e| names_storage(constraint, e.storage));
        }
        let storage = self.types.class_mro(class.as_str()).iter().find_map(|cn| {
            self.types
                .registry()
                .attr_elem_type_storage
                .get(cn.as_str(), attr)
                .copied()
        });
        let entry = storage.and_then(|storage| {
            let (admission, base) = self.nominal_type_admission(storage, false);
            (admission != super::resolution_caches::NominalAdmission::Refused && base == storage)
                .then_some(AttrElemKey {
                    storage,
                    key: (storage, false),
                })
        });
        self.caches
            .attr_elem_type_keys
            .insert((class, attr_sym), (generation, entry));
        entry.filter(|e| names_storage(constraint, e.storage))
    }

    /// Whether `value`, stored into the typed attribute `attr` (bare name) of
    /// an instance of `class`, satisfies its element constraint
    /// `constraint`. With a recorded element type (see the module docs) an
    /// element whose answer the memo holds costs one probe; otherwise, or
    /// without a record, this is [`Self::type_matches_value_memo`].
    // Cost: O(1) expected on a memo hit; else as `type_matches_value_memo`.
    pub(crate) fn attr_elem_type_matches(
        &mut self,
        class: Option<Symbol>,
        attr: &str,
        constraint: &str,
        value: &Value,
        memo: &mut crate::runtime::elem_type_memo::ElemTypeMemo,
    ) -> Result<bool, RuntimeError> {
        if let Some(class) = class
            && let Some(entry) = self.attr_elem_key(class, attr, constraint)
        {
            let storage = entry.storage;
            if let Some(answer) = self.remembered_keyed_match(storage.as_str(), value, entry.key) {
                #[cfg(debug_assertions)]
                self.debug_check_attr_elem_answer(entry, value, answer);
                return Ok(answer);
            }
            // A miss records its answer only where the running scope gives the
            // name the meaning the declaring scope recorded.
            let registered = self.types.registry().classes.contains_key(storage.as_str())
                || self.types.registry().roles.contains_key(storage.as_str());
            if storage.as_str().contains('\0')
                || self.admitted_type_names_itself(storage.as_str(), storage, registered)
            {
                return self.type_matches_keyed(storage.as_str(), value, entry.key);
            }
            // The running scope binds the name to another type: a plain
            // instance is checked against the recorded type in the registry
            // alone (its class's MRO and composed roles), which reads no
            // scope. Nothing is recorded.
            if registered
                && let Some(class) = value.plain_instance_class()
                && self.types.class_type_checks.is_empty()
            {
                let class_text = class.as_str();
                return Ok(self
                    .types
                    .class_mro(class_text)
                    .contains(&storage)
                    || self.class_does_role(class_text, storage.as_str()));
            }
        }
        // A name that a type of the running scope hides (`P::I` beside a `my
        // package P`) is the declaring scope's.
        match self.type_object_spelling(constraint) {
            Some(own) => self.type_matches_value_checked(&own, value),
            None => self.type_matches_value_memo(constraint, value, memo),
        }
    }

    /// Debug builds: a memo answer for a recorded element type agrees with
    /// the full check of the recorded type, where the running scope gives the
    /// name that meaning (ADR-21102 Amendment 1, §A1.3).
    #[cfg(debug_assertions)]
    fn debug_check_attr_elem_answer(&mut self, entry: AttrElemKey, value: &Value, answer: bool) {
        let storage = entry.storage;
        let registered = self.types.registry().classes.contains_key(storage.as_str())
            || self.types.registry().roles.contains_key(storage.as_str());
        if !storage.as_str().contains('\0')
            && !self.admitted_type_names_itself(storage.as_str(), storage, registered)
        {
            return;
        }
        let mut why = None;
        let full = self.type_matches_value_why_uncached(storage.as_str(), value, &mut why);
        debug_assert_eq!(
            full,
            answer,
            "attribute element memo disagrees with the full check of {:?}",
            storage.as_str()
        );
    }
}
