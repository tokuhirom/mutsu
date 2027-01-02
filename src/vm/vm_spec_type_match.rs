//! Type tests of a compiled body (ADR-22989) that look past one plain value:
//! a built-in list or hash on the left (`@v ~~ Positional:D`), alternatives on
//! the right (`$x ~~ (Array:D | List:D)`) and the Junction of a list's
//! elements (`@v.all ~~ Numeric`), which argument checks are made of (#21074).
//!
//! All of them run no user code; a value or type that could is left to the
//! frame.

use super::vm_smartmatch_type_lane::{
    SubscriptBase, bare_word_prefix, type_junction, type_subscript,
};
use super::*;
use crate::value::JunctionKind;

/// Whether `ops`, the right side of a match, joins bare type words only
/// (`A | B | C`, `A & B & C`).
// Cost: O(k), k = ops of the right side.
pub(super) fn joins_type_words(ops: &[OpCode]) -> bool {
    let Some((join, mut words)) = ops.split_last() else {
        return false;
    };
    let Some((_, count, _)) = type_junction(join) else {
        return false;
    };
    let mut seen = 0;
    while let Some((_, rest)) = bare_word_prefix(words) {
        seen += 1;
        words = rest;
    }
    words.is_empty() && seen == count
}

/// Whether `ops`, the right side of a match, are a whole `C[T]` of two type
/// names a compiled body can read.
// Cost: O(1).
pub(super) fn is_named_parameterization(body: &CompiledCode, ops: &[OpCode]) -> bool {
    matches!(
        type_subscript(body, ops),
        Some((SubscriptBase::Term(_) | SubscriptBase::Word(_), _))
    )
}

impl Interpreter {
    /// The constant of the `GetShadowableTerm` at body op `at`, as long as no
    /// import anywhere installed a term under the keyword.
    // Cost: O(1).
    pub(super) fn spec_keyword_term(&self, body: &CompiledCode, at: usize) -> Option<Value> {
        let OpCode::GetShadowableTerm {
            name_idx,
            fallback_idx,
        } = body.ops.get(at)?
        else {
            return None;
        };
        if self
            .module
            .export_term_override_names
            .contains(&body.const_sym(*name_idx))
        {
            return None;
        }
        body.constants.get(*fallback_idx as usize).cloned()
    }

    /// The type object the right side `ops` of a match in a compiled body
    /// names: a bare type word, or `C[T]` once an evaluation built that type.
    // Cost: the sites' memos plus one hash probe.
    pub(super) fn spec_named_type(&self, body: &CompiledCode, ops: &[OpCode]) -> Option<Value> {
        if let Some((word, [])) = bare_word_prefix(ops) {
            return self.spec_word_type(body, word);
        }
        let (base, arg) = type_subscript(body, ops)?;
        let base = match base {
            SubscriptBase::Term(name) => self.type_term_value(body, name)?,
            SubscriptBase::Word(word) => self.spec_word_type(body, word)?,
            SubscriptBase::Local(_) | SubscriptBase::Upvalue { .. } => return None,
        };
        let arg = self.spec_word_type(body, arg)?;
        self.smartmatch_rhs_parameterized_type(&base, &arg)
    }

    /// The type object a bare type word of a compiled body names, as the
    /// frame's type lane finds it, or as the word's memo answers the
    /// routine's own frame.
    // Cost: O(1), the site's memo.
    pub(super) fn spec_word_type(
        &self,
        body: &CompiledCode,
        (name_idx, chain_idx): (u32, Option<u32>),
    ) -> Option<Value> {
        self.smartmatch_rhs_word_type(body, name_idx, chain_idx)
            .or_else(|| {
                if let Some(chain_idx) = chain_idx
                    && !self.imports_leave_bare_word(body, name_idx, chain_idx)
                {
                    return None;
                }
                let value = self.bare_word_memo_answer_in_body(body, name_idx)?;
                matches!(value.view(), ValueView::Package(_)).then_some(value)
            })
    }

    /// `left ~~ (A | B | C)` for the `SmartMatchExpr` at body op `at`: the
    /// tests in order, up to the one that decides, and whether every test made
    /// is answered by the kind of `left`.
    // Cost: O(k) expected, k = alternatives tested.
    pub(super) fn spec_type_junction_match(
        &mut self,
        body: &CompiledCode,
        at: usize,
        left: &Value,
    ) -> Option<(bool, bool)> {
        let OpCode::SmartMatchExpr { rhs_end, .. } = body.ops.get(at)? else {
            return None;
        };
        let (join, mut words) = body.ops.get(at + 1..*rhs_end as usize)?.split_last()?;
        let (kind, _, operator) = type_junction(join)?;
        if self.has_declared_function_cached_sym(operator.as_str(), operator)
            || self.has_multi_candidates_cached_sym(operator)
        {
            return None;
        }
        let decides = matches!(kind, JunctionKind::Any);
        let mut by_kind = true;
        while !words.is_empty() {
            let ((name, chain), rest) = bare_word_prefix(words)?;
            let right = self.spec_word_type(body, (name, chain))?;
            let (matched, fixed) = self.spec_plain_type_match(left, right)?;
            by_kind &= fixed;
            if matched == decides {
                return Some((decides, by_kind));
            }
            words = rest;
        }
        Some((!decides, by_kind))
    }

    /// `left ~~ right` for a plain built-in list or hash `left` and a type
    /// object, as the frame's type lane answers it, when that runs no code.
    // Cost: O(1) expected; the first test of a pair also runs the match.
    pub(super) fn spec_container_type_match(&mut self, left: &Value, right: Value) -> Option<bool> {
        Self::builtin_container_kind(left)?;
        let ty = right.package_symbol()?;
        if let Some(matched) = self
            .remembered_scalar_type_match(left, ty)
            .or_else(|| self.builtin_list_against_user_class(left, &right))
        {
            return Some(matched);
        }
        // The elements of a typed container may be what a subset or a role
        // looks at: only a core type or a class is asked from here.
        if !self.spec_plain_builtin_constraint(ty.as_str())
            || self.has_user_method_sym(ty.as_str(), crate::sym!("ACCEPTS"))
        {
            return None;
        }
        self.type_lane_answer(left.clone(), right, (None, false, None), (false, false))
            .ok()?
            .0
            .as_bool()
    }

    /// The test of each eigenstate of a Junction of plain scalars against the
    /// core type object `right`, which takes no Junction itself. `None` for
    /// any other type.
    // Cost: O(e), e = eigenstates, one type test for each run of one kind.
    pub(super) fn spec_eigenstates_type_match(
        &mut self,
        (kind, values): (JunctionKind, &[Value]),
        right: &Value,
    ) -> Option<bool> {
        let ty = right.package_symbol()?;
        let root = ty.as_str().split(':').next()?;
        if matches!(root, "Mu" | "Junction") || !self.spec_plain_builtin_constraint(ty.as_str()) {
            return None;
        }
        let mut held = 0usize;
        let mut last: Option<(u32, bool)> = None;
        for v in values {
            let k = crate::opcode::spec_profile::observed_kind(v);
            let matched = match last {
                Some((seen, matched)) if seen == k => matched,
                _ => {
                    let (matched, by_kind) = self.spec_plain_type_match(v, right.clone())?;
                    last = by_kind.then_some((k, matched));
                    matched
                }
            };
            held += usize::from(matched);
        }
        Some(match kind {
            JunctionKind::Any => held > 0,
            JunctionKind::All => held == values.len(),
            JunctionKind::One => held == 1,
            JunctionKind::None => held == 0,
        })
    }

    /// `@list.all` (`any`, `one`, `none`) of an ordinary Array or List of
    /// plain scalars: the Junction of its elements.
    // Cost: O(n), n = elements.
    #[inline(never)]
    pub(super) fn spec_list_junction(&mut self, name: Symbol, target: &Value) -> Option<Value> {
        let kind = if name == crate::sym!("all") {
            JunctionKind::All
        } else if name == crate::sym!("any") {
            JunctionKind::Any
        } else if name == crate::sym!("one") {
            JunctionKind::One
        } else if name == crate::sym!("none") {
            JunctionKind::None
        } else {
            return None;
        };
        if Self::builtin_container_kind(target).is_none()
            || self.types.has_any_wrap_chains()
            || self.native_lever_a_user_override_sym(target, name)
        {
            return None;
        }
        let ValueView::Array(source, _) = target.view() else {
            return None;
        };
        let items = super::vm_list_assign_contents::private_source(&source);
        if items.is_lazy() || items.composition.is_composed() || items.has_native_backing() {
            return None;
        }
        let eigenstates = items
            .iter()
            .map(|v| {
                // An element whose container something holds (`f(@a[0])`)
                // gives its value.
                let v = if v.is_container_ref() {
                    v.deref_container()
                } else {
                    v.clone()
                };
                (v.is_builtin_scalar() && !v.is_nil()).then_some(v)
            })
            .collect::<Option<Vec<_>>>()?;
        Some(Value::junction(kind, eigenstates))
    }
}
