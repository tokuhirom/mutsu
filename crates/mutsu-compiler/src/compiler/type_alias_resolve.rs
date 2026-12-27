//! `constant` type aliases in type constraints, resolved at compile time
//! (#13728).
//!
//! `constant time = int64; sub f(time \year)` declares `f` with the
//! signature `:(int64 \year)` in rakudo: the alias is settled when the
//! signature compiles. Left to run time, mutsu looked the alias up by name
//! when the binder or a declaration's type check ran, through the frames that
//! called the routine, so a caller's same-named sigilless `my \time`
//! answered. The compiler's alias table ([`Compiler::type_aliases`]) is the
//! unit's `constant X = Type` declarations.

use super::Compiler;
use crate::ast::Stmt;
use crate::value::Value;

impl Compiler {
    /// `stmt` (a `SubDecl`) with each parameter type that names a `constant`
    /// type alias (`constant T = int64; sub f(T \x)`) replaced by the alias's
    /// target, or `None` when no parameter names one. Rakudo resolves the
    /// alias when it compiles the signature (`&f.signature` is `:(int64 \x)`);
    /// left to the binder, the name was looked up by name at call time, where
    /// a caller's same-named sigilless `my \T` answered (#13728).
    // Cost: O(p), p = parameters of the declaration's signatures.
    pub(super) fn with_param_type_aliases_resolved(&self, stmt: &Stmt) -> Option<Stmt> {
        let Stmt::SubDecl {
            param_defs,
            signature_alternates,
            return_type,
            ..
        } = stmt
        else {
            return None;
        };
        let main = self.param_defs_with_type_aliases_resolved(param_defs);
        let alternates: Vec<_> = signature_alternates
            .iter()
            .map(|(_, defs)| self.param_defs_with_type_aliases_resolved(defs))
            .collect();
        // The `--> T` return constraint is settled the same way (#21605).
        let returns = return_type
            .as_deref()
            .and_then(|tc| self.signature_type_resolved(tc));
        if main.is_none() && alternates.iter().all(Option::is_none) && returns.is_none() {
            return None;
        }
        let mut resolved = stmt.clone();
        if let Stmt::SubDecl {
            param_defs,
            signature_alternates,
            return_type,
            ..
        } = &mut resolved
        {
            if let Some(defs) = main {
                *param_defs = defs;
            }
            if let Some(returns) = returns {
                *return_type = Some(returns);
            }
            for ((_, defs), alt) in signature_alternates.iter_mut().zip(alternates) {
                if let Some(alt) = alt {
                    *defs = alt;
                }
            }
        }
        Some(resolved)
    }

    /// `defs` with each parameter type that names a `constant` type alias
    /// replaced by the alias's target ([`Self::resolve_type_alias_constraint`]),
    /// or `None` when no parameter names one (see
    /// [`Self::with_param_type_aliases_resolved`]).
    // Cost: O(p * a), p = `defs`, a = the alias chain's length (at most 16).
    pub(super) fn param_defs_with_type_aliases_resolved(
        &self,
        defs: &[crate::ast::ParamDef],
    ) -> Option<Vec<crate::ast::ParamDef>> {
        let resolved_at = |pd: &crate::ast::ParamDef| {
            self.signature_type_resolved(pd.type_constraint.as_deref()?)
        };
        if !defs.iter().any(|pd| resolved_at(pd).is_some()) {
            return None;
        }
        Some(
            defs.iter()
                .map(|pd| match resolved_at(pd) {
                    Some(resolved) => crate::ast::ParamDef {
                        type_constraint: Some(resolved),
                        ..pd.clone()
                    },
                    None => pd.clone(),
                })
                .collect(),
        )
    }

    /// The type a signature's constraint `tc` names once it is settled at
    /// compile time, or `None` when `tc` stays as written: a `constant` type
    /// alias names its target ([`Self::declared_type_alias_target`]), and a
    /// core type's spelling that a lexical class shadows (`my class Int { };
    /// sub g(Int $p)`) names that class's registered key, as a `my Int $x`
    /// declaration's does ([`Self::shadowed_core_type_constraint`], #22349).
    // Cost: O(a) for an alias, a = the alias chain's length (at most 16);
    // O(1) when no alias is declared, plus O(s) for a core type's spelling,
    // s = scope frames.
    pub(super) fn signature_type_resolved(&self, tc: &str) -> Option<String> {
        if !(self.type_aliases.is_empty() && self.outer_type_aliases.is_empty()) {
            let resolved = self.declared_type_alias_target(tc);
            if resolved != tc {
                return Some(resolved);
            }
        }
        self.shadowed_core_type_constraint(tc).or_else(|| {
            // The type arguments are part of the type's name, which has no white
            // space around them and spells out the source of a coercion
            // (`Array[Int()]`).
            (tc.contains('[') && (tc.contains("()") || tc.contains(char::is_whitespace)))
                .then(|| crate::type_smiley::name_empty_coercions(tc.to_string()))
                .filter(|named| named != tc)
        })
    }

    /// The constant index of the type constraint text at `tc_idx` with a
    /// `constant` type alias resolved ([`Self::resolve_type_alias_constraint`]):
    /// `tc_idx` itself when the text names no alias.
    // Cost: O(a), a = the alias chain's length (at most 16); O(1) in a unit
    // that declares no alias.
    pub(super) fn type_alias_resolved_constant(&mut self, tc_idx: u32) -> u32 {
        if self.type_aliases.is_empty() && self.outer_type_aliases.is_empty() {
            return tc_idx;
        }
        let Some(tc) = self
            .code
            .constants
            .get(tc_idx as usize)
            .and_then(|c| c.as_str().map(str::to_owned))
        else {
            return tc_idx;
        };
        let resolved = self.declared_type_alias_target(&tc);
        if resolved == tc {
            return tc_idx;
        }
        self.code.add_constant(Value::str(resolved))
    }

    /// The constant index of a variable's type constraint text at `tc_idx`
    /// with every lexical type in it spelled by its registered name, as an
    /// element type, a key type or a type argument too: what the running
    /// frame can see under the plain spelling may be another scope's type
    /// (#23149). `tc_idx` itself when the text names no lexical type.
    // Cost: O(w * s), w = words of the text, s = scope frames.
    pub(super) fn written_type_constant(&mut self, tc_idx: u32) -> u32 {
        let Some(tc) = self
            .code
            .constants
            .get(tc_idx as usize)
            .and_then(|c| c.as_str())
        else {
            return tc_idx;
        };
        match self.written_type_text(tc, false) {
            Some(written) => self.code.add_constant(Value::str(written)),
            None => tc_idx,
        }
    }

    /// `tc` with every lexical type in it spelled by its registered name, or
    /// `None` when it names none. `parameterized`: also the name in front of
    /// type arguments (`C` of `C[T]`), which a variable's type keeps as
    /// spelled: `C[T]` of a class with its own `^parameterize` is registered
    /// under that.
    // Cost: O(w * s), w = words of `tc`, s = scope frames.
    pub(super) fn written_type_text(&self, tc: &str, parameterized: bool) -> Option<String> {
        let is_separator =
            |c: char| matches!(c, '[' | ']' | '(' | ')' | '{' | '}' | ',' | ';' | ' ');
        let mut written = String::new();
        let mut renamed = false;
        for piece in tc.split_inclusive(is_separator) {
            let word = piece.trim_end_matches(is_separator);
            let kept = !parameterized && piece.ends_with('[');
            let (base, _) = crate::value::missing_param::strip_type_smiley(word);
            let member = self.written_lexical_member(base);
            match self
                .written_param_type(word)
                .or(member.as_deref())
                .filter(|n| !kept && n.contains('\u{0}'))
            {
                Some(registered) => {
                    written.push_str(registered);
                    written.push_str(&piece[base.len()..]);
                    renamed = true;
                }
                None => written.push_str(piece),
            }
        }
        renamed.then_some(written)
    }

    /// The constant a declaration's initializer is checked against: `tc` as
    /// [`Self::written_type_constant`] spells it, like the variable's own type.
    // Cost: O(w * s), w = words of `tc`, s = scope frames.
    pub(super) fn checked_type_constant(&mut self, tc: &str) -> u32 {
        let tc_idx = self.code.add_constant(Value::str(tc.to_string()));
        self.written_type_constant(tc_idx)
    }

    /// The type a declaration's constraint `tc` names once its `constant`
    /// type alias is settled ([`Self::resolve_type_alias_constraint`]), or
    /// `tc` itself when the alias chain ends at a package-qualified name.
    /// What `P::S` names is decided by `P`'s stash at run time: an `our
    /// constant S = P::S::S` there is the class, not the nested package
    /// `P::S` the spelling suggests, and the compiler sees neither. The
    /// alias's own name then resolves at run time, to the constant's value.
    /// A compound name of a class the current package scope declares is the
    /// exception: it names that class's registered key.
    // Cost: O(a + n), a = the alias chain's length (at most 16), n = the
    // resolved name's length.
    pub(super) fn declared_type_alias_target(&self, tc: &str) -> String {
        let resolved = self.resolve_type_alias_constraint(tc);
        if resolved != tc && crate::qualified::is_qualified_str(&resolved) {
            // A compound name of a class this package scope declares
            // (`class In::K {}; my constant T = In::K` in `package P`) is
            // that class: name it by its registered key, which no stash
            // decides and no caller's same-named alias can stand in for
            // (#21726).
            // At the top of the unit the alias's own name already resolves
            // to the class wherever the routine is called from.
            if self.current_package != "GLOBAL" {
                let (base, smiley) = crate::value::missing_param::strip_type_smiley(&resolved);
                let key =
                    crate::qualified::qualified_text(self.current_package.as_str(), base).resolve();
                if self.class_names_current_scope.contains(&key) {
                    return format!("{key}{}", smiley.unwrap_or(""));
                }
            }
            return tc.to_string();
        }
        resolved
    }
}
