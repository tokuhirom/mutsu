//! The declared type constraint of an attribute of the current `self`, as the
//! assignment paths read it on every `$!x = v` / `$.x = v` inside a method.
//!
//! The answer is a walk of `self`'s class MRO -- a sigil-collision scan, the
//! declaring class's type, and the nested-class qualification of that type --
//! and it depends on nothing but the class, the attribute name and the
//! registry. So it is memoized per `(class, attribute name)` and keyed on
//! [`crate::runtime::type_state::TypeState::registry_write_generation`]: every registry write goes through
//! `registry_mut()`, which bumps that generation on acquisition, so a later
//! class declaration, `augment` or MOP change cannot leave a stale answer
//! behind. It over-invalidates (any registry write drops every answer), which
//! costs one re-walk per attribute per write and never a wrong answer.
//! Debug builds re-derive the answer on every hit and assert it matches.

use super::*;

/// Per-`(class, attribute name)` memo of the declared attribute type
/// constraint, valid at [`Self::generation`].
#[derive(Default)]
pub(crate) struct AttrTypeConstraintCache {
    answers: rustc_hash::FxHashMap<(Symbol, Symbol), Option<String>>,
    generation: Option<u64>,
}

impl Interpreter {
    /// The class of the current `self` (the instance under a mixin).
    pub(crate) fn self_instance_class(&self) -> Option<Symbol> {
        instance_class_of(&self.get_env_self()?)
    }

    /// The class whose declaration of the attribute spelled `attr_name` the
    /// running method means, `class` being the class of `self`: a private
    /// `$!x` is the one of the class the method was written in, which may be a
    /// parent of `class` with an attribute of the same name.
    // Cost: O(1) when the method is one of `class`; otherwise O(a + d), a =
    // attributes the method's class declares, d = ancestors of `class`.
    pub(crate) fn attr_declaring_class(&self, class: Symbol, attr_name: &str) -> Symbol {
        // `$!x` is spelled `!x` here, `@!x` and `%!x` with their sigil.
        let Some(bare) = attr_name.trim_start_matches(['@', '%']).strip_prefix('!') else {
            return class;
        };
        self.attr_declaring_class_for(class, self.lexical_attr_owner(Some(class)), bare)
    }

    /// The class whose declaration of the private attribute `bare` code written
    /// in `owner` means on an object of `class`: `owner` when it is a parent
    /// that declares one, otherwise `class`.
    // Cost: O(1) when `owner` is `class`; otherwise O(a + d), a = attributes
    // `owner` declares, d = ancestors of `class`.
    pub(super) fn attr_declaring_class_for(
        &self,
        class: Symbol,
        owner: Option<Symbol>,
        bare: &str,
    ) -> Symbol {
        let declares = |owner: &Symbol| {
            *owner != class
                && self
                    .types
                    .registry()
                    .classes
                    .get(owner.as_str())
                    .is_some_and(|def| def.attributes.iter().any(|attr| attr.name == bare))
                // A block of a method of `class` may run inside a method of an
                // unrelated class.
                && self.types.mro_syms_readonly(class.as_str()).contains(owner)
        };
        owner.filter(declares).unwrap_or(class)
    }

    /// Look up the declared type constraint of an attribute of the current
    /// `self` instance, walking the MRO on a miss.
    // Cost: O(1) on a hit (two hash probes); O(d * a) on a miss, see
    // `attr_type_constraint_uncached`.
    pub(crate) fn self_attr_type_constraint(&self, attr_name: &str) -> Option<String> {
        self.self_attr_type_constraint_sym(attr_name, Symbol::intern(attr_name))
    }

    /// [`Self::self_attr_type_constraint`] for a caller that already holds
    /// `attr_name`'s interned form.
    // Cost: O(1) on a hit; O(d * a) on a miss.
    pub(crate) fn self_attr_type_constraint_sym(
        &self,
        attr_name: &str,
        attr_sym: Symbol,
    ) -> Option<String> {
        let self_val = self.get_env_self()?;
        self.self_attr_type_constraint_of(&self_val, attr_name, attr_sym)
    }

    /// [`Self::self_attr_type_constraint_sym`] for a caller that already holds
    /// the invocant `self_val`.
    // Cost: as `self_attr_type_constraint_sym`, without the invocant lookup.
    pub(crate) fn self_attr_type_constraint_of(
        &self,
        self_val: &Value,
        attr_name: &str,
        attr_sym: Symbol,
    ) -> Option<String> {
        let class = self.attr_declaring_class(self.attr_declaring_start(self_val)?, attr_name);
        let declared = self.attr_type_constraint_of_class(class, attr_name, attr_sym)?;
        Some(match instance_class_of(self_val) {
            Some(_) => declared,
            None => self.role_argument_type(declared),
        })
    }

    /// The declared type of a mixed-in role's attribute with the role's type
    /// parameter (`has T $!w` of `role R[::T]`) read as the argument the
    /// running method has for it.
    // Cost: O(1) hashed probes, O(|declared|) for the text.
    fn role_argument_type(&self, declared: String) -> String {
        let base = crate::type_smiley::strip_type_smiley(&declared);
        let argument = Symbol::lookup(base).and_then(|sym| self.env().get_sym(sym));
        match argument.map(Value::view) {
            Some(ValueView::Package(name)) if name.as_str() != base => {
                format!("{name}{}", &declared[base.len()..])
            }
            _ => declared,
        }
    }

    /// Where the lookup of an attribute declaration of `self_val` starts: its
    /// class, or, for a value that is no object (`5 but R`), the role whose
    /// method is running, the only one that can name its attributes.
    // Cost: O(1).
    pub(super) fn attr_declaring_start(&self, self_val: &Value) -> Option<Symbol> {
        instance_class_of(self_val).or_else(|| {
            let mixed_in = self_val.with_deref(|v| matches!(v.view(), ValueView::Mixin(..)));
            let owner = mixed_in.then(|| self.lexical_attr_owner(None))??;
            self.types.is_role(owner.as_str()).then_some(owner)
        })
    }

    fn attr_type_constraint_of_class(
        &self,
        class: Symbol,
        attr_name: &str,
        attr_sym: Symbol,
    ) -> Option<String> {
        let generation = self.types.registry_write_generation();
        let key = (class, attr_sym);
        {
            let mut cache = self.types.attr_type_constraint_cache.borrow_mut();
            if cache.generation != Some(generation) {
                cache.answers.clear();
                cache.generation = Some(generation);
            } else if let Some(hit) = cache.answers.get(&key) {
                debug_assert_eq!(
                    *hit,
                    self.attr_type_constraint_uncached(class.as_str(), attr_name),
                    "stale attribute type constraint for {class}.{attr_name}"
                );
                return hit.clone();
            }
        }
        let answer = self.attr_type_constraint_uncached(class.as_str(), attr_name);
        // The walk reads the registry only, but guard against a write made
        // during it all the same: remember the answer only for the generation
        // it was computed under.
        if self.types.registry_write_generation() == generation {
            self.types
                .attr_type_constraint_cache
                .borrow_mut()
                .answers
                .insert(key, answer.clone());
        }
        answer
    }

    /// [`Self::self_attr_type_constraint`] for an explicit class, uncached.
    // Cost: O(d * a), d = ancestors of `class_name`, a = attributes declared
    // per ancestor (the sigil-collision scan).
    fn attr_type_constraint_uncached(&self, class_name: &str, attr_name: &str) -> Option<String> {
        let (bare, sigil) = if let Some((bare, _)) = crate::value::attr_twigil_base(attr_name) {
            (
                bare,
                crate::value::attr_twigil_sigil(attr_name).unwrap_or('$'),
            )
        } else {
            (attr_name, '$')
        };
        // One MRO for the whole lookup: an `Arc` of the registry's cached C3
        // order, where this used to copy it into `String`s up to three times
        // per attribute store (ADR-0121 D1).
        let mro = self.types.mro_syms_readonly(class_name);
        let has_sigil_collision = mro.iter().any(|cls| {
            self.types
                .registry()
                .classes
                .get(cls.as_str())
                .is_some_and(|class_def| {
                    class_def
                        .attributes
                        .iter()
                        .any(|attr| attr.name == bare && attr.sigil != sigil)
                })
        });
        let tc = if has_sigil_collision {
            mro.iter().find_map(|cls| {
                self.types
                    .registry()
                    .classes
                    .get(cls.as_str())
                    .and_then(|class_def| {
                        class_def
                            .attributes
                            .iter()
                            .find(|attr| attr.name == bare && attr.sigil == sigil)
                            .and_then(|attr| attr.type_constraint.clone())
                    })
            })?
        } else {
            self.get_attr_type_constraint(class_name, bare)?
        };
        // A nested class type (`class URI { class Authority {}; has Authority
        // $.authority }`) is declared by its short name but registered fully
        // qualified — resolve it so the reset type object dispatches methods.
        if !self.types.registry().classes.contains_key(&tc) {
            let tc_sym = Symbol::intern(&tc);
            for cls in mro.iter() {
                let qualified = crate::qualified::qualified(*cls, tc_sym).as_str();
                if self.types.registry().classes.contains_key(qualified) {
                    return Some(self.with_attr_smiley(&mro, bare, qualified));
                }
            }
        }
        Some(self.with_attr_smiley(&mro, bare, &tc))
    }

    /// `tc` with the `:D` / `:U` smiley the attribute was declared with, so a
    /// store enforces definiteness (`has Int:D $.n; $!n = Nil` dies).
    // Cost: O(d), d = ancestors in `mro`.
    fn with_attr_smiley(&self, mro: &[Symbol], bare: &str, tc: &str) -> String {
        let smiley = mro.iter().find_map(|cls| {
            self.types
                .registry()
                .classes
                .get(cls.as_str())
                .and_then(|cd| cd.attribute_smileys.get(bare))
                .filter(|s| matches!(s.as_str(), "D" | "U"))
                .cloned()
        });
        match (smiley, mro.first()) {
            (Some(smiley), _) => Self::join_constraint_smiley(tc, &smiley),
            // The role of a value that is no object (`5 but R`).
            (None, Some(role)) if self.types.is_role(role.as_str()) => {
                self.types.with_role_attr_smiley(role.as_str(), bare, tc)
            }
            _ => tc.to_string(),
        }
    }
}

/// The class of an invocant value (the instance under a mixin).
// Cost: O(1).
fn instance_class_of(self_val: &Value) -> Option<Symbol> {
    self_val.with_deref(|v| match v.view() {
        ValueView::Instance { class_name, .. } => Some(class_name),
        ValueView::Mixin(inner, _) => match inner.view() {
            ValueView::Instance { class_name, .. } => Some(class_name),
            _ => None,
        },
        _ => None,
    })
}
