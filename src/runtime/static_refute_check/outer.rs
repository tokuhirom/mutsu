//! The routine outside an EVAL'd unit that one of its calls reaches (#24135).

use std::borrow::Cow;
use std::sync::Arc;

use crate::ast::ParamDef;
use crate::symbol::wk;
use crate::value::{FunctionDefHostExt, Value, ValueView};

use super::{Declared, Interpreter, Rules};

/// What a call from an EVAL'd unit reaches outside it.
pub(super) enum Outer {
    /// A routine, by the rules and signatures that judge the call.
    Judged(OuterCallee),
    /// A family the pass does not judge.
    Unjudged,
}

/// The signatures a call from an EVAL'd unit is judged by.
pub(super) struct OuterCallee {
    pub(super) rules: Rules,
    signatures: Vec<(Arc<Vec<ParamDef>>, Option<String>)>,
}

impl OuterCallee {
    // Cost: O(c), c = signatures.
    pub(super) fn declared(&self) -> Vec<Declared<'_>> {
        self.signatures
            .iter()
            .map(|(params, return_type)| Declared {
                params: Cow::Borrowed(params.as_slice()),
                return_type: return_type.as_deref(),
            })
            .collect()
    }
}

impl Outer {
    /// Whether the two judge a call alike: the same rules over signatures
    /// written the same.
    // Cost: O(c) for two code objects of one declaration, else O(c * p),
    // c = signatures, p = parameters of one.
    fn same_as(&self, other: &Outer) -> bool {
        // Two code objects of one declaration share its parameter list.
        let shared = |a: &OuterCallee, b: &OuterCallee| {
            a.signatures.len() == b.signatures.len()
                && a.signatures
                    .iter()
                    .zip(&b.signatures)
                    .all(|((a, a_of), (b, b_of))| Arc::ptr_eq(a, b) && a_of == b_of)
        };
        let written = |callee: &OuterCallee| -> Vec<String> {
            callee
                .declared()
                .iter()
                .map(|d| Interpreter::build_signature_string(&d.params, d.return_type, None))
                .collect()
        };
        match (self, other) {
            (Outer::Judged(a), Outer::Judged(b)) => {
                a.rules == b.rules && (shared(a, b) || written(a) == written(b))
            }
            _ => false,
        }
    }
}

impl Interpreter {
    /// What a call of `name` reaches where an EVAL'd unit runs: the
    /// `{*}`-only proto of a family, the candidates of a family without a
    /// written proto, or an `only` sub. `None` when there is no such routine,
    /// or it is a core or `Test` one or a code value under another name.
    ///
    /// The scope's `&name` binding and the routine the registry has under the
    /// name can be two declarations (a block's `sub` over the program's
    /// `proto`); then nothing is judged.
    // Cost: one resolution of `&name`, plus O(c * p), c = candidates,
    // p = parameters of one.
    pub(super) fn outer_callee(&self, name: &str) -> Option<Outer> {
        if Self::is_builtin_function(name)
            || crate::builtins::rakudo_candidates::is_core_sub_name(name)
            || Self::is_test_function_name(name)
        {
            return None;
        }
        if let Some(operator) = self.outer_only_operator(name) {
            return Some(operator);
        }
        let resolved = self.outer_callee_of(name, &self.resolve_code_var(name).into_deref());
        let family = matches!(&resolved, Some(Outer::Judged(callee)) if callee.rules != Rules::Only);
        if family && self.has_declared_function(name) {
            return Some(Outer::Unjudged);
        }
        let amp = crate::runtime::dispatch_key::amp_sym(crate::symbol::Symbol::intern(name));
        let Some(bound) = self.env.get_sym(amp) else {
            return resolved;
        };
        match (self.outer_callee_of(name, &bound.deref_container()), resolved) {
            (Some(bound), Some(resolved)) if bound.same_as(&resolved) => Some(resolved),
            (None, None) => None,
            _ => Some(Outer::Unjudged),
        }
    }

    /// The definition that the operator `name` (`postfix:<!>`) runs when it is
    /// a single `sub`: neither a `proto` nor a family of candidates.
    // Cost: the lookups of the name.
    pub(in crate::runtime) fn only_operator_def(
        &self,
        name: &str,
    ) -> Option<Arc<crate::ast::FunctionDef>> {
        (!self.has_proto(name) && !self.has_multi_candidates_unindexed(name))
            .then(|| self.resolve_function(name))
            .flatten()
    }

    /// [`Self::outer_callee`] for an operator declared as a single `sub` that
    /// no code variable of the scope stands for: read off its definition,
    /// where `resolve_code_var` would make a code object of it. `None` leaves
    /// the name to that.
    // Cost: the lookups of the name.
    fn outer_only_operator(&self, name: &str) -> Option<Outer> {
        if !["infix:<", "prefix:<", "postfix:<"]
            .iter()
            .any(|category| name.starts_with(category))
            || crate::qualified::is_qualified_str(name)
            || crate::runtime::accessors::normalize_categorical_operator_name(name) != name
        {
            return None;
        }
        let amp = crate::runtime::dispatch_key::amp_sym(crate::symbol::Symbol::intern(name));
        if self.env.get_sym(amp).is_some() || !self.resolve_all_multi_candidates(name).is_empty() {
            return None;
        }
        let def = self.only_operator_def(name)?;
        let compiled = def
            .compiled
            .get::<crate::compiled_lazy::RoutineBody>()
            .is_some();
        // A routine without a written signature may read placeholders or `@_`.
        if def.dispatchee().is_some()
            || !compiled
            || def.param_defs.is_empty()
            || !def.name.with_str(|own| own == name)
        {
            return None;
        }
        Some(Outer::Judged(OuterCallee {
            rules: Rules::Only,
            signatures: vec![(def.param_defs.clone(), def.return_type.clone())],
        }))
    }

    /// [`Self::outer_callee`] for the code object `value`.
    // Cost: O(c), c = candidates.
    fn outer_callee_of(&self, name: &str, value: &Value) -> Option<Outer> {
        let ValueView::Sub(data) = value.view() else {
            return None;
        };
        let signature = |routine: &Value, of_proto: bool| match routine.view() {
            ValueView::Sub(data) => {
                let params = match (data.param_defs.is_empty(), data.params.is_empty()) {
                    (false, _) => data.param_defs.clone(),
                    (true, false) => Arc::new(crate::ast::placeholder_params(&data.params, false)),
                    // A `sub` may read `@_`, which nothing here shows.
                    (true, true) if !of_proto => return None,
                    (true, true) => Arc::default(),
                };
                Some((params, self.callable_return_type(routine)))
            }
            _ => None,
        };
        let judged = |rules, signatures: Option<Vec<_>>| {
            Some(signatures.map_or(Outer::Unjudged, |signatures| {
                Outer::Judged(OuterCallee { rules, signatures })
            }))
        };
        if let Some(candidates) = data.env.get_sym(wk::multi_dispatch_candidates()) {
            if let Some(proto) = data.env.get_sym(wk::multi_dispatch_declared_proto()) {
                return judged(Rules::Proto, signature(proto, true).map(|one| vec![one]));
            }
            // The body of the proto takes the call, whatever the candidates.
            if data.env.contains_key_sym(wk::multi_dispatch_proto()) {
                return Some(Outer::Unjudged);
            }
            let ValueView::Array(candidates, _) = candidates.view() else {
                return Some(Outer::Unjudged);
            };
            return judged(Rules::Multi, candidates.iter().map(|one| signature(one, false)).collect());
        }
        let named = data.name.with_str(|n| n == name);
        let routine = !data.is_bare_block && data.compiled_routine.is_some();
        (named && routine)
            .then(|| judged(Rules::Only, signature(value, false).map(|one| vec![one])))
            .flatten()
    }
}
