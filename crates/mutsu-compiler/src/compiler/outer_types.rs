//! The types that a class or role declared in a routine takes from the scopes
//! around the routine: its parents, its roles and the types of its attributes
//! (#24597). They are looked up by name when the declaration runs, where the
//! caller of the routine may have a type of the same name.

use super::Compiler;
use crate::ast::Stmt;

impl Compiler {
    /// The types of the scopes around this code that the declaration of `own`
    /// names, as `header` spells them and in its `body`, each with its
    /// registered name. A type this code or the body declares is not listed:
    /// the lookup finds it first, unless a scalar has the same name.
    // Cost: O(b + w * s), b = members of the body, w = words of the spelled
    // types, s = scopes in the chain; O(1) for code with no scope around it.
    pub(super) fn outer_types_named<'a>(
        &self,
        own: &str,
        header: impl Iterator<Item = &'a str>,
        body: &[Stmt],
    ) -> Vec<(String, String)> {
        let mut types: Vec<(String, String)> = Vec::new();
        // A scalar of the spelling takes the binding of the type beside it.
        let beside_scalar = |word: &str| self.local_map.contains_key(word);
        let own = crate::qualified::unqualified_part(crate::symbol::Symbol::intern(own)).as_str();
        let mut note = |spelled: &str| {
            for word in spelled.split(['[', ']', '(', ')', '{', '}', ',', ';', ' ']) {
                let word = crate::type_smiley::strip_type_smiley(word);
                if word.is_empty()
                    || word == own
                    || types.iter().any(|(known, _)| known == word)
                    || self.class_body_type(word).is_some()
                    || (!beside_scalar(word)
                        && self
                            .local_scopes
                            .iter()
                            .any(|frame| frame.type_in_scope(word).is_some()))
                {
                    continue;
                }
                if let Some(registered) = self.written_param_type(word) {
                    types.push((word.to_string(), registered.to_string()));
                }
            }
        };
        header.for_each(&mut note);
        for member in crate::ast::scope_members(body) {
            match member {
                Stmt::DoesDecl { name, .. } => note(name.as_str()),
                Stmt::HasDecl {
                    type_constraint: Some(constraint),
                    ..
                } => note(constraint),
                _ => {}
            }
        }
        types
    }
}
