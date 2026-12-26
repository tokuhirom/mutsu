//! A lexical type's identity against a constraint spelled by its short name.
//!
//! A `my class K` is stored under `K\u{0}<decl-id>` (ADR-0047 P1), and a type
//! check that only has the source spelling `K` matches its instance through
//! the demangled name. That bridge must not reach a *different* registered
//! type of the same spelling: a block's `my class K` is not the unit's package
//! `class K` (#21834).

use super::*;

impl Interpreter {
    /// Whether `constraint` (smiley allowed) names a registered type other
    /// than the lexical type stored as `lexical_key`.
    // Cost: O(1), four registry hash probes.
    pub(super) fn names_other_registered_type(&self, constraint: &str, lexical_key: &str) -> bool {
        let (base, _) = strip_type_smiley(constraint);
        base != lexical_key && lexical_key.contains('\u{0}') && self.has_type_direct(base)
    }

    /// Whether the plain type name `base` spells more than one registered
    /// type: a lexical one next to a package one or to another lexical one.
    // Cost: O(1) when no lexical type of the spelling exists; else the
    // registry probes, O(k) in the lexical types of the spelling.
    pub(crate) fn type_spelling_is_ambiguous(&self, base: &str) -> bool {
        crate::symbol::may_have_lexical_storage(crate::qualified::known_symbol(base))
            && self.types.registry().has_lexical_type_key_for(base)
            && (self.has_type_direct(base) || self.types.unique_lexical_type_key(base).is_none())
    }

    /// `constraint`, recorded by a declaration that stores a lexical type by
    /// its registered name, spelled so that it cannot name a running scope's
    /// `my` type: a plain name in it is the package's type (#23111). `None`
    /// when the plain spelling names one type anyway. The arguments of a
    /// parameterized type are pinned one by one (`Array[CORE::C]`).
    // Cost: as `type_spelling_is_ambiguous`, per type name in `constraint`.
    pub(crate) fn package_type_spelling(&self, constraint: &str) -> Option<String> {
        let (base, _) = strip_type_smiley(constraint);
        if let Some((generic, inner)) = parse_generic_constraint(base) {
            let args = super::type_matching::split_generic_args(inner);
            let pinned: Vec<_> = args
                .iter()
                .map(|arg| self.package_type_spelling(arg.trim()))
                .collect();
            if pinned.iter().all(Option::is_none) {
                return None;
            }
            let args: Vec<String> = pinned
                .into_iter()
                .zip(args)
                .map(|(own, arg)| own.unwrap_or_else(|| arg.trim().to_string()))
                .collect();
            let smiley = &constraint[base.len()..];
            return Some(format!("{generic}[{}]{smiley}", args.join(",")));
        }
        // `P::I` names another type where a `my package P` is in scope; a
        // registered name (`P\0<id>::I`) says which one it is.
        let ambiguous = match crate::qualified::split_first(crate::qualified::known_symbol(base)) {
            Some((head, _)) => {
                !base.contains('\u{0}')
                    && !base.starts_with("CORE::")
                    && crate::symbol::may_have_lexical_storage(crate::qualified::known_symbol(head))
            }
            None => self.type_spelling_is_ambiguous(base),
        };
        (ambiguous && self.has_type_direct(base)).then(|| format!("CORE::{constraint}"))
    }

    /// [`Self::package_type_spelling`] for the name of a type object, or a type
    /// a declaration recorded by its registered name: a core
    /// type's plain name is that type, and not a `my class` that took the name
    /// over, whose type object carries its storage name (#24407).
    // Cost: as `package_type_spelling`, plus one catalog probe when a lexical
    // type of the spelling exists.
    pub(crate) fn type_object_spelling(&self, name: &str) -> Option<String> {
        self.package_type_spelling(name).or_else(|| {
            let (base, _) = strip_type_smiley(name);
            (crate::symbol::may_have_lexical_storage(crate::qualified::known_symbol(base))
                && self.types.registry().has_lexical_type_key_for(base)
                && crate::builtin_types::catalog::builtin_type_info(base).is_some())
            .then(|| format!("CORE::{name}"))
        })
    }

    /// The name of the type object an unset attribute recorded as
    /// `constraint` holds.
    // Cost: as `nominal_type_object_name_for_constraint`.
    pub(crate) fn attr_type_object_name(&self, constraint: &str) -> String {
        match self.type_object_spelling(constraint) {
            Some(own) => self.nominal_type_object_name_for_constraint(&own),
            None => self.nominal_type_object_name_for_constraint(constraint),
        }
    }

    /// Whether `value` is of the type a declaration recorded as `constraint`:
    /// an attribute's type, or the element or key type of a container, which a
    /// store in any scope checks (#23149).
    // Cost: one type check.
    pub(crate) fn declared_type_accepts(
        &mut self,
        constraint: &str,
        value: &crate::value::Value,
    ) -> Result<bool, crate::value::RuntimeError> {
        match self.type_object_spelling(constraint) {
            Some(own) => self.type_matches_value_checked(&own, value),
            None => self.type_matches_value_checked(constraint, value),
        }
    }

    /// [`Self::declared_type_accepts`] without a failing `where`'s exception.
    // Cost: one type check.
    pub(crate) fn declared_type_matches(
        &mut self,
        constraint: &str,
        value: &crate::value::Value,
    ) -> bool {
        match self.type_object_spelling(constraint) {
            Some(own) => self.type_matches_value(&own, value),
            None => self.type_matches_value(constraint, value),
        }
    }

    /// Whether every storage name (`C\0<id>`) in `constraint` is a registered
    /// type's.
    // Cost: O(n) plus a registry probe per name, n = length of `constraint`.
    pub(crate) fn names_registered_lexical_types(&self, constraint: &str) -> bool {
        constraint
            .split(['[', ']', '(', ')', '{', '}', ',', ';', ' '])
            .filter(|word| word.contains('\u{0}'))
            .all(|word| self.has_type_direct(strip_type_smiley(word).0))
    }
}
