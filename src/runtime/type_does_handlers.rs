//! `does TYPE` in the header of a class or a role that a `trait_mod:<does>` of
//! the program's own takes (#25008): the type is then no part of the
//! composition, and the handler runs once the type object exists.

use super::*;
use crate::ast::var_does::HANDLER;
use std::borrow::Cow;

/// The parents of a class header, its `does` types, the pre-evaluated bracket
/// arguments aligned with the parents, and the `custom_traits` entries of the
/// `does` types a handler takes.
type SplitParents<'a> = (
    Vec<String>,
    Vec<String>,
    Cow<'a, [Option<&'a [crate::opcode::DeclTraitArg]>]>,
    Vec<String>,
);

impl Interpreter {
    /// Whether a *typed* user candidate of the trait handler `handler` matches
    /// `call_args` (`[class_type, parent_type]`): a candidate whose SECOND
    /// positional parameter carries a non-universal type constraint that the
    /// parent satisfies. Used to route `is KnownParent` and `does KnownRole`
    /// through the trait (Raku's desugaring of both) only when a user overrode
    /// it for that parent type. An unconstrained `(Mu, Mu)`-style candidate
    /// (which would match every parent) is deliberately NOT counted, so
    /// ordinary inheritance is untouched. See `advent2011-day14` AOP.
    // Cost: one candidate selection over the handler's candidates.
    pub(crate) fn typed_trait_candidate_matches(
        &mut self,
        handler: &str,
        call_args: &[Value],
    ) -> bool {
        // A probe: a candidate whose `where` dies is not an override.
        let matches = self
            .resolve_all_matching_candidates(handler, call_args)
            .unwrap_or_default();
        matches.iter().any(|def| {
            def.param_defs
                .iter()
                .filter(|p| !p.named && !p.is_invocant)
                .nth(1)
                .and_then(|p| p.type_constraint.as_deref())
                .is_some_and(|tc| {
                    let base = tc.trim_end_matches(":U").trim_end_matches(":D");
                    !matches!(base, "Mu" | "Any" | "Cool" | "")
                })
        })
    }

    /// The `custom_traits` entry of `does COMPOSER` on the type `target` when
    /// the program's own handler has to say what it means: `composer` is a
    /// class, which nothing composes, or a role a candidate asks for.
    // Cost: O(1) without a handler, else one candidate selection.
    pub(super) fn handled_type_does(&mut self, target: &str, composer: &str) -> Option<String> {
        if !self.has_trait_mod_handler(HANDLER) {
            return None;
        }
        let is_role = self.types.registry().roles.contains_key(composer);
        // The type the header is of does not exist yet: any type stands for it.
        let mut takes = |doee: &str| {
            let args = [doee, composer].map(|name| Value::package(Symbol::intern(name)));
            self.typed_trait_candidate_matches(HANDLER, &args)
        };
        let handled = takes("Any") || takes(target) || (!is_role && self.types.names_a_class(composer));
        handled.then(|| crate::ast::routine_trait::does_name(composer))
    }

    /// Takes the `does` types a handler of the program's own takes out of the
    /// header of the class `name`.
    // Cost: O(d * c + p * d), d = `does` types, c = the handler's candidates,
    // p = parents; O(1) for a class with no `does`, or without a handler.
    pub(super) fn split_handled_does<'a>(
        &mut self,
        name: &str,
        parents: Vec<String>,
        does_parents: Vec<String>,
        pre_args: Cow<'a, [Option<&'a [crate::opcode::DeclTraitArg]>]>,
    ) -> SplitParents<'a> {
        let handled: Vec<(String, String)> = does_parents
            .iter()
            .filter_map(|role| Some((role.clone(), self.handled_type_does(name, role)?)))
            .collect();
        if handled.is_empty() {
            return (parents, does_parents, pre_args, Vec::new());
        }
        let kept = |parent: &String| !handled.iter().any(|(role, _)| role == parent);
        let pre_args = if pre_args.len() == parents.len() {
            pre_args
                .iter()
                .zip(&parents)
                .filter(|(_, parent)| kept(parent))
                .map(|(args, _)| *args)
                .collect::<Vec<_>>()
                .into()
        } else {
            pre_args
        };
        (
            parents.into_iter().filter(kept).collect(),
            does_parents.into_iter().filter(kept).collect(),
            pre_args,
            handled.into_iter().map(|(_, entry)| entry).collect(),
        )
    }
}
