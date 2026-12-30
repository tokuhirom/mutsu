//! The parameters of a signature, declared from left to right.
//!
//! The default, the `where` clause and the shape of a parameter see the
//! parameter itself and those to its left. A name that one further right
//! declares is the enclosing scope's there, and that parameter may not declare
//! it any more:
//!
//! ```raku
//! my $a = 5;
//! sub f($b = $a, $a = 1) { }   # ERROR: $a is already bound to an outer symbol
//! ```
//!
//! Without an enclosing `$a` the read is one of an undeclared variable, which
//! the undeclared-variable scan reports. A block in the signature (`{ $a }`,
//! `do { $a }`) is a code object of its own, and rakudo lets its reads be.

use super::{Ctx, ScopeDiagnostic, ScopeKind, code_key, decl_key};
use crate::ast::{Expr, ParamDef};
use crate::ast_visit::VisitMut;
use crate::parser::primary::span_text::span_text;

/// The keys of the names `params` that no definition has: those are declared
/// as the walk reaches them ([`Ctx::declare_param`]).
// Cost: O(p·d), p = names, d = definitions, nested ones included.
pub(super) fn undefined_param_keys(params: &[String], param_defs: &[ParamDef]) -> Vec<String> {
    let mut keys: Vec<_> = params.iter().filter_map(|name| decl_key(name)).collect();
    let mut pending: Vec<&ParamDef> = param_defs.iter().collect();
    while let Some(def) = pending.pop() {
        if let Some(key) = decl_key(&def.name) {
            keys.retain(|name| *name != key);
        }
        let nested = [&def.sub_signature, &def.outer_sub_signature];
        pending.extend(nested.into_iter().flatten().flatten());
    }
    keys
}

impl Ctx {
    /// Records a read of the enclosing `key` by a parameter of the innermost
    /// signature the walk is directly in.
    // Cost: O(d), d = lexical scope depth.
    pub(super) fn note_signature_read(&mut self, key: &str) {
        for depth in (0..self.scopes.len()).rev() {
            let scope = &self.scopes[depth];
            if scope.declared.contains(key) {
                return;
            }
            if scope.in_signature {
                // Rakudo looks no further for a routine, which may be declared
                // further down, or in the default of `[$x] = [$x]`.
                let enclosing = key.starts_with('&')
                    || scope.in_destructured_default
                    || self.scopes[..depth].iter().any(|scope| {
                        scope.declared.contains(key) || scope.imported.contains_key(key)
                    });
                if enclosing {
                    self.scopes[depth].signature_reads.insert(key.to_string());
                }
                return;
            }
            // The code of a `* + $a` is no block.
            if scope.kind != ScopeKind::Transparent {
                return;
            }
        }
    }

    /// Declares `param` in the innermost scope, unless a parameter to its left
    /// has read the enclosing variable of that name.
    // Cost: O(l), l = length of the parameter.
    pub(super) fn declare_param(&mut self, param: &ParamDef) {
        let key = decl_key(&param.name).or_else(|| code_key(&param.name));
        let (Some(key), Some(scope)) = (key, self.scopes.last_mut()) else {
            return;
        };
        let read = !param.sigilless && scope.signature_reads.contains(&key);
        if !key.starts_with('&') {
            scope.declared.insert(key.clone());
        }
        if read && self.found.is_none() {
            let span = param.spans.param;
            let at = span_text(span)
                .and_then(|text| text.find(&key))
                .and_then(|at| Some(span.from + u32::try_from(at).ok()?));
            let line = self.line_of(at);
            self.found = Some(ScopeDiagnostic::OuterRedeclaration(key, line, at));
        }
    }

    /// Visits the default of `[$x, $y] = …`, whose variables are declared
    /// after it, unlike that of the renamed `:a(:$b) = …`, and takes it out of
    /// `param`.
    // Cost: that of the walk of the default.
    pub(super) fn visit_destructured_default(&mut self, param: &mut ParamDef) -> Option<Expr> {
        if param.sub_signature.is_none() || param.named_alias {
            return None;
        }
        let mut default = param.default.take()?;
        let depth = self.scopes.len();
        self.at_param(|c| {
            c.scopes[depth - 1].in_destructured_default = true;
            c.visit_expr_mut(&mut default);
            c.scopes[depth - 1].in_destructured_default = false;
        });
        Some(default)
    }

    /// Runs `f` at a parameter of the innermost scope.
    // Cost: O(1) besides `f`.
    pub(super) fn at_param(&mut self, f: impl FnOnce(&mut Ctx)) {
        let depth = self.scopes.len();
        let Some(scope) = self.scopes.last_mut() else {
            return;
        };
        let outer = std::mem::replace(&mut scope.in_signature, true);
        f(self);
        self.scopes[depth - 1].in_signature = outer;
    }
}
