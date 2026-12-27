//! Whether a `::`-qualified parameter type names a type (#20015).
//!
//! Rakudo rejects `sub f(Foo::Nope $x)` at compile time ("Invalid typename
//! 'Foo::Nope' in parameter declaration.") just as it rejects a bare unknown
//! name, also under a loaded module (`use M; sub f(M::Nope $x)`). The bare
//! check (`validate_param_type_constraints`) skipped every qualified name; this
//! answers it, erring toward "known" exactly as the bare check does: a name is
//! unknown only when nothing could be its declaration.

use super::*;

/// The pseudo-packages a qualified name can start with (`CORE::Int`,
/// `GLOBAL::Foo`, `OUR::Bar`): such a name is resolved at run time, not here.
const PSEUDO_PACKAGES: &[&str] = &[
    "CORE",
    "GLOBAL",
    "OUR",
    "MY",
    "OUTER",
    "CALLER",
    "CALLERS",
    "DYNAMIC",
    "UNIT",
    "SETTING",
    "PROCESS",
    "COMPILING",
    "CLIENT",
    "LEXICAL",
    "OUTERS",
    "PARENT",
    "SELF",
];

impl Interpreter {
    /// Whether the qualified parameter type `tc` may name a type: anything not
    /// a plain `Ident::Ident...` chain counts (a capture, a dynamic `::($x)`, a
    /// pseudo-package), and so does a name the registry resolves, or whose full
    /// name or last segment the unit (its `use`d modules' sources included)
    /// declares -- the same scope-blind widening as for a bare name, so a type
    /// a package block declares (`package Foo { class Bar {} }`) is
    /// `Foo::Bar`.
    // Cost: O(s) for the s segments of `tc`, plus a few registry probes.
    pub(super) fn qualified_param_type_is_known(
        &self,
        tc: &str,
        declared_types: &std::collections::HashSet<String>,
        declared_packages: &std::collections::HashSet<String>,
    ) -> bool {
        let segments = crate::qualified::segments(crate::qualified::known_symbol(tc));
        let plain_chain = segments.iter().all(|seg| {
            let seg = seg.as_str();
            seg.starts_with(|c: char| c.is_alphabetic() || c == '_')
                && seg
                    .chars()
                    .all(|c| c.is_alphanumeric() || c == '_' || c == '-' || c == '\'')
        });
        if !plain_chain || PSEUDO_PACKAGES.contains(&segments[0].as_str()) {
            return true;
        }
        let last = segments[segments.len() - 1].as_str();
        declared_types.contains(tc)
            || declared_types.contains(last)
            // A package of that name is rejected later, as insufficiently
            // type-like, exactly as a bare one is.
            || declared_packages.contains(tc)
            || self.is_declared_package(tc)
            || self.is_resolvable_type(tc)
            // A RakuAST node class (`RakuAST::Node`), answered by the measured
            // hierarchy rather than the registry.
            || crate::rakuast::hierarchy::entry(tc).is_some()
            || self.has_type(tc)
            || self.lexical_member_type(tc).is_some()
            || self.is_type_alias_constant(tc)
            || self.term_value(tc).is_some()
            // An enum value (`Order::Less`).
            || self.enum_param_value(tc).is_some()
            || super::undeclared_decl_type::is_setting_only_type(tc)
    }
}
