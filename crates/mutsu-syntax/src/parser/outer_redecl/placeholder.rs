//! A placeholder parameter (`$^a`, `@:b`) declares its plain name in its block
//! from where it is first written. A plain `$a` before it in the same block
//! means an outer variable, which rakudo refuses as
//! `X::Placeholder::NonPlaceholder`, and one the block declares itself is an
//! `X::Redeclaration`. A plain name nothing declares is left to the scan for
//! undeclared variables.

use super::redeclared::Declared;
use super::{Ctx, Scope, ScopeDiagnostic, ScopeKind};

impl Ctx {
    /// The innermost scope is that of `kind`.
    // Cost: O(1).
    pub(super) fn mark_kind(&mut self, kind: ScopeKind) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.kind = kind;
        }
    }

    /// The scope a placeholder written here is a parameter of.
    // Cost: O(d), d = the desugared scopes around it.
    fn placeholder_owner(&self) -> Option<usize> {
        self.scopes
            .iter()
            .rposition(|scope| !matches!(scope.kind, ScopeKind::Header | ScopeKind::Transparent))
    }

    /// Checks the placeholder `sigil` + `name` (`^a`, `:a`) against what its
    /// block has used and declared, and declares its plain name.
    // Cost: O(d + |name|), d = lexical scope depth.
    pub(super) fn declare_placeholder(&mut self, sigil: char, name: &str) {
        let Some(plain) = name.strip_prefix(['^', ':']) else {
            return;
        };
        let starts_name = |c: char| c.is_alphabetic() || c == '_';
        let Some(owner) = self
            .placeholder_owner()
            .filter(|_| plain.starts_with(starts_name))
            // A method refuses the placeholder itself.
            .filter(|owner| self.scopes[*owner].kind != ScopeKind::Method)
        else {
            return;
        };
        let symbol = format!("{sigil}{plain}");
        let earlier = self.scopes[owner].symbols.get(symbol.as_str()).copied();
        let used = &self.scopes[owner].ref_outer;
        if self.found.is_some() {
            return;
        }
        match earlier {
            Some(Declared::Variable(_) | Declared::Routine { .. }) => {
                let placeholder = format!("{sigil}{name}");
                self.found = Some(ScopeDiagnostic::RedeclaredByPlaceholder(
                    placeholder,
                    self.line,
                ));
                return;
            }
            Some(Declared::Implied) => return,
            None => {}
        }
        if used.contains(&symbol) {
            self.found = Some(ScopeDiagnostic::NonPlaceholder {
                variable: symbol,
                placeholder: format!("{sigil}{name}"),
                routine: self.scopes[owner].kind == ScopeKind::Sub,
                line: self.line,
            });
            return;
        }
        let scope: &mut Scope = &mut self.scopes[owner];
        scope
            .symbols
            .insert(symbol.clone().into(), Declared::Implied);
        scope.declared.insert(symbol);
    }

    /// Records a mention of the code variable `&name` that is no call.
    // Cost: O(d + |name|), d = lexical scope depth.
    pub(super) fn reference_code(&mut self, name: &str) {
        let symbol = format!("&{name}");
        let Some((inner, outer)) = self.scopes.split_last_mut() else {
            return;
        };
        if !inner.symbols.contains_key(symbol.as_str())
            && outer
                .iter()
                .any(|scope| scope.symbols.contains_key(symbol.as_str()))
        {
            inner.ref_outer.insert(symbol);
        }
    }
}
