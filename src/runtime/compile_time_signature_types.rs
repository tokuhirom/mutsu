//! The types the signatures of a declaration composed at parse time name.
//!
//! Such a declaration is compiled on its own, without the scopes around it
//! ([`Interpreter::compose_parse_time_package`]), but its methods keep the
//! signatures that compile makes. The compiler is told what the names in them
//! mean there, so that a caller's lexical type of the same spelling is not
//! taken for one of them (#23111).

use super::*;
use crate::ast::{ParamDef, Stmt};
use crate::ast_visit::{Visit, walk_param, walk_stmt};

/// The plain type names a declaration's signatures are written with.
#[derive(Default)]
struct SignatureTypes {
    names: rustc_hash::FxHashSet<String>,
}

impl SignatureTypes {
    fn note(&mut self, constraint: Option<&String>) {
        if let Some(constraint) = constraint {
            let base = crate::type_smiley::strip_type_smiley(constraint);
            if !base.contains([':', '[', '(']) && !self.names.contains(base) {
                self.names.insert(base.to_string());
            }
        }
    }
}

impl<'ast> Visit<'ast> for SignatureTypes {
    fn visit_param(&mut self, param: &'ast ParamDef) {
        self.note(param.type_constraint.as_ref());
        walk_param(self, param);
    }

    fn visit_stmt(&mut self, stmt: &'ast Stmt) {
        if let Stmt::SubDecl { return_type, .. } | Stmt::MethodDecl { return_type, .. } = stmt {
            self.note(return_type.as_ref());
        }
        walk_stmt(self, stmt);
    }
}

impl Interpreter {
    /// The classes and roles the signatures of `decl` name at this point of
    /// the parse, each with the name the registry holds it under: a lexical
    /// one of the open scopes, else one declared in `GLOBAL`.
    // Cost: O(n + v), n = size of the declaration, v = the types of the open
    // scopes.
    pub(crate) fn composed_signature_types(&self, decl: &Stmt) -> Vec<(String, String)> {
        let mut signature = SignatureTypes::default();
        signature.visit_stmt(decl);
        if signature.names.is_empty() {
            return Vec::new();
        }
        let mut types: Vec<(String, String)> = crate::parser::scope_lexical_types()
            .into_iter()
            .filter(|(spelled, _)| signature.names.remove(spelled))
            .collect();
        if self.current_package_is_global_name() {
            let registry = self.types.registry();
            types.extend(
                signature
                    .names
                    .into_iter()
                    .filter(|name| {
                        registry.classes.contains_key(name.as_str())
                            || registry.roles.contains_key(name.as_str())
                    })
                    .map(|name| (name.clone(), name)),
            );
        }
        types
    }
}
