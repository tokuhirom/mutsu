//! `$x ~~ C[T]` where `C[T]` is a class with a role mixed in (`CArray[num64]`),
//! remembered per (left side, type object) for one registry generation.
//!
//! The protocol takes such a type apart on every match: the base type first,
//! then each role with its arguments, ~20k instructions. Find-clusters asks
//! `$v ~~ CArray[num64]` of its arguments on every call (#21074).
//!
//! What the answer may depend on decides what is remembered:
//!
//! - an instance answers by its class alone when its class decides its type
//!   checks ([`Interpreter::memo_receiver_class`]), and a nominal type's
//!   object by its name. A mixin type object on the left is a new value at each
//!   evaluation of `C[T]` and keys nothing;
//! - the base type and the roles are nominal types and the role arguments
//!   plain type names, so no subset's `where` runs;
//! - the type has no user `ACCEPTS` and no class configures a `type_check`;
//! - for an instance, the protocol's own arm for these types gave the answer
//!   (it leaves [`MIXIN_TYPE_WITNESS`]), not an earlier one.

use super::super::*;

/// What the protocol's arm for a mixin type object leaves in
/// `caches.type_lane_witness` in place of a type's name.
const MIXIN_TYPE_WITNESS: &str = "\u{1}mixin-type";

/// The left side of a remembered match.
#[derive(Clone, Copy, PartialEq, Eq, Hash)]
pub(crate) enum MatchLeft {
    /// An instance, by its class.
    Instance(Symbol),
    /// The type object of a nominal type, by its name.
    TypeObject(Symbol),
}

/// A remembered match against one mixin type object.
#[derive(Clone, Copy)]
pub(crate) struct MixinTypeAnswer {
    /// The answer, or `None` when the protocol has to run each time.
    matched: Option<bool>,
    /// The answer holds for every instance of the class, so a hit does not
    /// look at the instance.
    any_instance: bool,
}

/// The most pairs the table holds before it starts over.
const MIXIN_TYPE_ANSWERS_CAP: usize = 256;

/// The table, with the registry generation it was filled under. Each entry
/// holds the type object whose word is in its key, which keeps the word its.
#[derive(Default)]
pub(crate) struct MixinTypeAnswers {
    generation: u64,
    answers: rustc_hash::FxHashMap<(MatchLeft, u64), (MixinTypeAnswer, Value)>,
}

impl MixinTypeAnswers {
    // Cost: O(1) expected.
    fn get(&self, generation: u64, left: MatchLeft, right: &Value) -> Option<MixinTypeAnswer> {
        if self.generation != generation {
            return None;
        }
        self.answers
            .get(&(left, right.nanbox_bits()))
            .map(|(answer, _)| *answer)
    }

    // Cost: O(1) amortized.
    fn insert(
        &mut self,
        generation: u64,
        left: MatchLeft,
        right: &Value,
        answer: MixinTypeAnswer,
    ) {
        if self.generation != generation || self.answers.len() >= MIXIN_TYPE_ANSWERS_CAP {
            self.answers.clear();
            self.generation = generation;
        }
        self.answers
            .insert((left, right.nanbox_bits()), (answer, right.clone()));
    }
}

// Cost: O(1).
fn match_left(left: &Value) -> Option<MatchLeft> {
    if let Some(class) = left.plain_instance_class() {
        return Some(MatchLeft::Instance(class));
    }
    left.package_symbol().map(MatchLeft::TypeObject)
}

impl Interpreter {
    /// The remembered answer of `left ~~ right` for a mixin type object
    /// `right`. An instance of the very class `right` creates its instances as
    /// (`CArray[num64].new`) is answered here the first time too.
    // Cost: O(1) expected: a header read, a generation read and one hash
    // probe, plus `memo_receiver_class` for an instance of another class; the
    // first match of an instance also `own_mixin_type_verdict`.
    pub(crate) fn remembered_mixin_type_match(
        &mut self,
        left: &Value,
        right: &Value,
    ) -> Option<bool> {
        if !right.is_mixin_value() {
            return None;
        }
        let key = match_left(left)?;
        let generation = self.types.registry_decl_generation();
        if let Some(MixinTypeAnswer {
            matched,
            any_instance,
        }) = self.caches.mixin_type_answers.get(generation, key, right)
        {
            return match key {
                MatchLeft::Instance(class) if !any_instance && matched.is_some() => self
                    .memo_receiver_class(left, class)
                    .then_some(matched)
                    .flatten(),
                _ => matched,
            };
        }
        let MatchLeft::Instance(class) = key else {
            return None;
        };
        let own = self.own_mixin_type_verdict(class, right)?;
        let answer = MixinTypeAnswer {
            matched: Some(own),
            any_instance: true,
        };
        self.caches
            .mixin_type_answers
            .insert(generation, key, right, answer);
        Some(own)
    }

    /// `Some(true)` for an instance of `class`, the class the mixin type
    /// object `right` creates its instances as, when the type composes no
    /// `ACCEPTS`: no earlier arm of the protocol can answer then.
    // Cost: O(1) expected: the composition's `ACCEPTS` probe and
    // `mixin_class_of_type_object`'s word cache.
    fn own_mixin_type_verdict(&self, class: Symbol, right: &Value) -> Option<bool> {
        if !class.as_str().contains("+{") || self.types.mixin_composes_method(right, "ACCEPTS") {
            return None;
        }
        let made = self.types.mixin_class_of_type_object(right)?;
        (made == class.as_str()).then_some(true)
    }

    /// Called by the protocol's arm for a mixin type object: it answered
    /// `matched`.
    // Cost: O(1).
    pub(crate) fn note_mixin_type_witness(&mut self, matched: bool) {
        self.caches.type_lane_witness = Some((crate::sym!(MIXIN_TYPE_WITNESS), matched));
    }

    /// After a full match of `left` against the mixin type object `right` that
    /// answered `matched`, remember the answer when the conditions in the
    /// module docs hold, or that it cannot be remembered.
    // Cost: O(p + a), p = parts of the two types, a = their role arguments,
    // once per pair and registry generation; then O(1).
    pub(crate) fn remember_mixin_type_match(
        &mut self,
        left: &Value,
        right: &Value,
        matched: bool,
    ) {
        let witness = self.caches.type_lane_witness.take();
        let Some(key) = match_left(left) else {
            return;
        };
        let generation = self.types.registry_decl_generation();
        // Settled by an earlier match, which a left side or a type that runs
        // the protocol each time does not change.
        if self
            .caches
            .mixin_type_answers
            .get(generation, key, right)
            .is_some()
        {
            return;
        }
        let holds = self.types.class_type_checks.is_empty()
            && match key {
                MatchLeft::Instance(class) => {
                    witness == Some((crate::sym!(MIXIN_TYPE_WITNESS), matched))
                        && self.memo_receiver_class(left, class)
                }
                MatchLeft::TypeObject(name) => self.names_plain_nominal_type(name),
            }
            && self.mixin_of_nominal_types(right)
            && !self.types.mixin_composes_method(right, "ACCEPTS");
        let answer = MixinTypeAnswer {
            matched: holds.then_some(matched),
            any_instance: false,
        };
        self.caches
            .mixin_type_answers
            .insert(generation, key, right, answer);
    }

    /// Whether `ty` is a mixin type object whose base type and roles are
    /// nominal types without a user `ACCEPTS` and whose role arguments are
    /// plain type names.
    // Cost: O(p + a), p = its parts, a = the role arguments.
    fn mixin_of_nominal_types(&mut self, ty: &Value) -> bool {
        let Some(parts) = Self::mixin_type_object_parts(ty) else {
            return false;
        };
        parts.iter().all(|part| match part.view() {
            ValueView::Package(name) => {
                self.names_plain_nominal_type(name)
                    && !self.has_user_method_of(name, crate::symbol::wk::accepts_method())
            }
            ValueView::ParametricRole {
                base_name,
                type_args,
            } => {
                self.names_plain_nominal_type(base_name)
                    && type_args.iter().all(|arg| {
                        arg.package_symbol()
                            .is_some_and(|arg| self.names_type_without_where(arg))
                    })
            }
            _ => false,
        })
    }

    /// Whether `name` is a nominal type's and means that type here.
    // Cost: as `nominal_memo_type_admitted`.
    fn names_plain_nominal_type(&mut self, name: Symbol) -> bool {
        self.nominal_memo_type_admitted(name, false)
    }

    /// Whether the role argument `name` (`num64`, `Int`) is a type that runs
    /// no `where` when it is compared, and means itself here.
    // Cost: O(1) expected: two registry probes and one scope lookup.
    fn names_type_without_where(&self, name: Symbol) -> bool {
        let text = name.as_str();
        {
            let registry = self.types.registry();
            if registry.subsets.contains_key(text) || registry.enum_types.contains_key(text) {
                return false;
            }
        }
        !text.contains(['[', ':']) && self.admitted_type_names_itself(text, name, false)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_pair_inserted_again_takes_no_more_room() {
        let mut table = MixinTypeAnswers::default();
        let left = MatchLeft::TypeObject(Symbol::intern("Int"));
        let right = Value::package(Symbol::intern("Str"));
        let answer = MixinTypeAnswer {
            matched: None,
            any_instance: false,
        };
        for _ in 0..3 {
            table.insert(1, left, &right, answer);
        }
        assert_eq!(table.answers.len(), 1);
        assert!(table.get(1, left, &right).is_some());
        assert!(table.get(2, left, &right).is_none());
    }
}
