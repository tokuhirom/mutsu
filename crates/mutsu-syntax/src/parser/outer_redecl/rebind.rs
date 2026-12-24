//! A `:=` whose target a signature or a term declaration fixed for good:
//! `sub f($x) { $x := 1 }` is `X::Bind::Rebind` at compile time.
//!
//! The scope walk (the parent module) records, for every name a scope
//! declares, whether it can be bound again; a bind asks the innermost scope
//! that declares its target.

use super::{Ctx, ScopeDiagnostic};
use crate::ast::var_marks::TermMark;
use crate::ast::{ConstantSigil, ParamDef, Stmt};

/// Whether a declared name can be the target of `:=`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Rebind {
    Allowed,
    /// A parameter without `is rw` or `is copy`.
    Parameter,
    /// An `&` parameter.
    Code,
    /// A sigilless name.
    Term,
    /// A name with no container of its own to replace: a `constant` with a
    /// sigil, a native variable, a placeholder, the implicit `@_` and `%_`.
    /// This one is `X::Bind`.
    Unbindable,
}

/// The key of a declared or bound name: its sigil and name, with `\` for a
/// sigilless one. `None` for a name with a twigil and for a package-qualified
/// or compiler-made one.
// Cost: O(|name|).
fn bind_key(name: &str, sigilless: bool) -> Option<String> {
    let (sigil, base) = match name.chars().next()? {
        c @ ('@' | '%' | '$' | '&' | '\\') => (c, &name[1..]),
        _ => ('$', name),
    };
    let sigil = if sigilless { '\\' } else { sigil };
    let first = base.chars().next()?;
    if !(first.is_alphabetic() || first == '_') || base.starts_with("__") || base.contains(':') {
        return None;
    }
    Some(format!("{sigil}{base}"))
}

/// Whether a declaration's type is a native one (`int $x`).
// Cost: O(|name|).
fn is_native(type_constraint: Option<&str>) -> bool {
    type_constraint.is_some_and(crate::native_types::is_native_type_name)
}

/// What a parameter lets `:=` do to its name.
// Cost: O(t), t = traits of the parameter.
fn param_rebind(def: &ParamDef) -> Rebind {
    if def.sigilless {
        Rebind::Term
    } else if def.traits.iter().any(|t| t == "rw")
        || def.traits.iter().any(|t| t == "copy") && !is_native(def.type_constraint.as_deref())
    {
        Rebind::Allowed
    } else if def.name.starts_with('&') {
        Rebind::Code
    } else {
        Rebind::Parameter
    }
}

/// What each of `defs`, sub-signatures included, declares.
// Cost: O(p), p = parameters, nested ones included.
pub(super) fn param_rebinds<'a>(
    defs: impl IntoIterator<Item = &'a ParamDef>,
) -> Vec<(String, Rebind)> {
    let mut declared = Vec::new();
    let mut pending: Vec<&ParamDef> = defs.into_iter().collect();
    while let Some(def) = pending.pop() {
        if let Some(nested) = &def.sub_signature {
            pending.extend(nested);
        }
        if let Some(nested) = &def.outer_sub_signature {
            pending.extend(nested);
        }
        declared.extend(bind_key(&def.name, def.sigilless).map(|key| (key, param_rebind(def))));
    }
    declared
}

impl Ctx {
    /// Records that the innermost scope declares `name`.
    // Cost: O(|name|).
    pub(super) fn note_rebind(&mut self, name: &str, sigilless: bool, rebind: Rebind) {
        if let Some(key) = bind_key(name, sigilless)
            && let Some(scope) = self.scopes.last_mut()
        {
            scope.rebinds.insert(key, rebind);
        }
    }

    /// Records the one parameter of a block, which has no traits: `name` with
    /// a `\` in front if it is sigilless.
    // Cost: O(|name|).
    pub(super) fn note_block_param(&mut self, name: &str) {
        let rebind = match name.chars().next() {
            Some('\\') => Rebind::Term,
            Some('&') => Rebind::Code,
            _ => Rebind::Parameter,
        };
        self.note_rebind(name, name.starts_with('\\'), rebind);
    }

    /// Records the parameters of the innermost scope ([`param_rebinds`]).
    // Cost: O(p), p = parameters.
    pub(super) fn note_params(&mut self, params: Vec<(String, Rebind)>) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.rebinds.extend(params);
        }
    }

    /// Records the variable a `Stmt::VarDecl` declares.
    // Cost: O(|name|).
    pub(super) fn note_var_decl(&mut self, stmt: &Stmt) {
        if let Stmt::VarDecl {
            name,
            marks,
            constant,
            type_constraint,
            ..
        } = stmt
        {
            let sigilless = marks.term != TermMark::No || *constant == Some(ConstantSigil::Term);
            let scalar = !name.starts_with(['@', '%', '&']);
            let rebind = if sigilless {
                Rebind::Term
            } else if constant.is_some() || scalar && is_native(type_constraint.as_deref()) {
                Rebind::Unbindable
            } else if marks.pointy_readonly {
                // The parameter of a `with` or `given` block.
                Rebind::Parameter
            } else {
                Rebind::Allowed
            };
            self.note_rebind(name, sigilless, rebind);
        }
    }

    /// Checks the target of a `:=`.
    // Cost: O(d + |name|), d = lexical scope depth.
    pub(super) fn check_rebind(&mut self, name: &str) {
        if self.found.is_some() {
            return;
        }
        if name
            .trim_start_matches(['@', '%', '&'])
            .starts_with(['^', ':'])
        {
            self.found = Some(ScopeDiagnostic::Unbindable(self.line));
            return;
        }
        let Some(key) = bind_key(name, name.starts_with('\\')) else {
            return;
        };
        // A block without parameters has a topic of its own, which the walk
        // does not record: only the declaring scope itself answers for `$_`.
        let depth = if key == "$_" { 1 } else { self.scopes.len() };
        let rebind = self
            .scopes
            .iter()
            .rev()
            .take(depth)
            .find_map(|scope| scope.rebinds.get(&key).copied());
        // An `@_` or `%_` that no scope declares is the routine's implicit one.
        let implicit = rebind.is_none() && depth > 1 && matches!(key.as_str(), "@_" | "%_");
        if implicit || rebind == Some(Rebind::Unbindable) {
            self.found = Some(ScopeDiagnostic::Unbindable(self.line));
        } else if let Some(rebind) = rebind.filter(|r| *r != Rebind::Allowed) {
            let symbol = key.trim_start_matches('\\').to_string();
            self.found = Some(ScopeDiagnostic::Rebind(symbol, rebind, self.line));
        }
    }
}
