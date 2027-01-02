//! `OpCode::LexImportBuiltinOp`: a built-in operator used lexically inside a
//! block whose `use` imported user candidates for it (ADR-8751 stage 2).
//!
//! `multi infix:<+>(Foo, Foo)` imported by `{ use M; ... }` adds to the
//! built-in `+` for that block only. The import binds the candidates in the
//! block's lexical import set, as a dispatcher value that falls back to the
//! built-in (`with_builtin_operator_fallback`), and puts nothing in the
//! routine registry, so code written outside the block never sees them.
//! The operator's own opcode (`Add`) and every other op that applies it (a
//! compound assignment, a reduction, a hyper) consult user candidates through
//! one funnel, `try_user_infix`. This prefix makes the bound candidates that
//! funnel's first answer for the duration of the op after it: a candidate
//! that accepts the operands answers, and the built-in answers the rest,
//! Junction operands threaded as the op threads them.
//!
//! The scope is the routine frame the op runs in. A candidate's own body, or
//! a user method the built-in calls to coerce an operand, runs in a frame of
//! its own and sees only what its own code imported.

use super::*;
use crate::runtime::dispatch_state::LexicalOperatorScope;

impl Interpreter {
    /// Run the op at `ip + 1` with the user candidates of the built-in
    /// operator `name_idx` that one of the import sets of chain `chain_idx`
    /// binds, or as it is when none binds them. Returns the ip after that op.
    // Cost: O(1) when no import set binds an operator or this site already
    // found the operator unbound or its dispatcher (this import-set
    // generation); else an O(c) probe, c = enclosing `use`-blocks; plus the op
    // at ip + 1.
    pub(super) fn exec_lex_import_builtin_op_site(
        &mut self,
        code: &CompiledCode,
        ip: usize,
        chain_idx: u32,
        name_idx: u32,
        compiled_fns: &CompiledFns,
    ) -> Result<usize, RuntimeError> {
        if self
            .module
            .lex_import_site_known_absent(code, chain_idx, name_idx)
        {
            return Ok(ip + 1);
        }
        if self
            .module
            .lex_import_site_takes_carrays_only(code, chain_idx, name_idx)
            && self.subscript_target_is_list(code, ip + 1)
        {
            return Ok(ip + 1);
        }
        let sites = code.constants.len();
        let generation = self.module.lexical_imports.generation();
        let memoizable = self.module.builtin_op_fallback_depth == 0;
        let name = code.const_sym(name_idx);
        // The dispatcher this site found last, while no import set changed.
        let remembered = code.lex_import_sites.operator_dispatcher(
            sites,
            name_idx as usize,
            generation,
            chain_idx,
        );
        let dispatcher = remembered.clone().or_else(|| {
            code.lexical_import_chains
                .get(chain_idx as usize)
                .and_then(|chain| self.lexical_import_operator_binding(chain, name))
                .and_then(|binding| match binding {
                    crate::runtime::lexical_imports::LexicalImport::Code(value)
                        if crate::runtime::lexical_imports::is_builtin_operator_dispatcher(
                            &value,
                        ) =>
                    {
                        Some(value)
                    }
                    _ => None,
                })
        });
        if memoizable
            && remembered.is_none()
            && let Some(dispatcher) = &dispatcher
        {
            code.lex_import_sites.remember_operator_dispatcher(
                sites,
                name_idx as usize,
                generation,
                chain_idx,
                dispatcher.clone(),
            );
            Self::note_carray_subscript_import(code, (chain_idx, name_idx), generation, dispatcher);
        }
        let mut next_ip = ip + 1;
        let Some(dispatcher) = dispatcher else {
            if memoizable {
                code.lex_import_sites.remember_operator_absent(
                    sites,
                    name_idx as usize,
                    generation,
                    chain_idx,
                );
            }
            return Ok(next_ip);
        };
        // A family that shadows the built-in (a plain `sub infix:<**>`, a
        // user `proto`) replaces the operator, so a reduction or hyper over it
        // folds with the dispatcher itself, as one over a user operator does:
        // with the candidates merely in scope, the fold's native path never
        // asks them (`[**] 2, 3` stayed `8`, #17771).
        // `[Z+]` applies the operator inside `Z`, so it runs with it in scope.
        let folds_the_operator = match code.ops.get(ip + 1) {
            Some(OpCode::Reduction(spec)) => {
                let base = code.reduction_spec(*spec).base_str();
                crate::compiled_operator::infix_names(base).infix == name
            }
            Some(OpCode::HyperOp { .. }) => true,
            _ => false,
        };
        if folds_the_operator
            && dispatcher_shadows_core(&dispatcher)
            && self.exec_lex_import_meta_site(code, ip, chain_idx, name_idx, compiled_fns)?
        {
            return Ok(ip + 2);
        }
        self.dispatch
            .lexical_operator_scopes
            .push(LexicalOperatorScope {
                name,
                dispatcher,
                depth: self.routine_stack().len(),
            });
        let result = self.exec_one_single(
            code,
            &mut next_ip,
            compiled_fns,
            crate::vm::vm_poll::DispatchPolls::enter(code),
        );
        self.dispatch.lexical_operator_scopes.pop();
        result.map(|()| next_ip)
    }

    /// The dispatcher over the user candidates of the built-in operator
    /// `name` in scope for the op running in this routine frame
    /// ([`Self::exec_lex_import_builtin_op_site`]).
    // Cost: O(s), s = nested operator scopes (usually 0 or 1).
    pub(crate) fn lexical_operator_dispatcher(&self, name: &str) -> Option<&Value> {
        let scopes = &self.dispatch.lexical_operator_scopes;
        if scopes.is_empty() {
            return None;
        }
        let depth = self.routine_stack().len();
        scopes
            .iter()
            .rev()
            .find(|scope| scope.depth == depth && scope.name.as_str() == name)
            .map(|scope| &scope.dispatcher)
    }

    /// [`Self::try_lexical_operator_candidates`] for a call site that is not
    /// an operator opcode but applies the built-in operator `name` for the
    /// import sets of chain `chain_idx` of the running code: the subscript
    /// adverb builtin (`%m{...}:k`) applies `postcircumfix:<{ }>` this way.
    /// `None` when no set binds `name`'s candidates.
    // Cost: O(c) probe, c = enclosing `use`-blocks; on a hit the ranking and the
    // winner's call (`try_captured_candidates`).
    pub(crate) fn try_lexical_import_operator_at(
        &mut self,
        chain_idx: u32,
        name: &str,
        args: Vec<Value>,
    ) -> Option<Result<Option<Value>, RuntimeError>> {
        if self.module.lexical_imports.read().operator_sets.is_empty() {
            return None;
        }
        let chain = self
            .running_code()?
            .lexical_import_chains
            .get(chain_idx as usize)?
            .clone();
        let name_sym = Symbol::intern(name);
        let dispatcher = match self.lexical_import_operator_binding(&chain, name_sym)? {
            crate::runtime::lexical_imports::LexicalImport::Code(value)
                if crate::runtime::lexical_imports::is_builtin_operator_dispatcher(&value) =>
            {
                value
            }
            _ => return None,
        };
        self.dispatch
            .lexical_operator_scopes
            .push(LexicalOperatorScope {
                name: name_sym,
                dispatcher,
                depth: self.routine_stack().len(),
            });
        let result = self.try_lexical_operator_candidates(name, args);
        self.dispatch.lexical_operator_scopes.pop();
        result
    }

    /// Whether the family of the operator `name` that a lexical import or a
    /// `sub EXPORT` hook bound for the running code carries a user `proto`,
    /// which shadows the core routine's candidates.
    // Cost: O(s) probe of the operator scopes, plus one family lookup.
    pub(crate) fn imported_operator_family_shadows_core(&self, name: &str) -> bool {
        if self
            .lexical_operator_dispatcher(name)
            .is_some_and(dispatcher_shadows_core)
        {
            return true;
        }
        Symbol::lookup(name)
            .and_then(|sym| self.unit_visible_captured_family(sym))
            .is_some_and(|family| dispatcher_shadows_core(&family))
    }

    /// Whether [`Self::lexical_operator_dispatcher`] has an answer for `name`.
    // Cost: O(s), as there; O(1) with no operator scope open.
    #[inline]
    pub(crate) fn lexical_operator_in_scope(&self, name: &str) -> bool {
        !self.dispatch.lexical_operator_scopes.is_empty()
            && self.lexical_operator_dispatcher(name).is_some()
    }

    /// Call the user candidate of the built-in operator `name` in scope for
    /// this op that accepts `args`. `None` when no operator scope binds
    /// `name`; `Some(None)` when one does but no candidate accepts `args`, so
    /// the operator's own body runs.
    // Cost: O(s) probe; on a hit the ranking and the winner's call
    // (`try_captured_candidates`).
    pub(crate) fn try_lexical_operator_candidates(
        &mut self,
        name: &str,
        args: Vec<Value>,
    ) -> Option<Result<Option<Value>, RuntimeError>> {
        let dispatcher = self.lexical_operator_dispatcher(name)?.clone();
        let ValueView::Sub(data) = dispatcher.view() else {
            return None;
        };
        let candidates: Vec<Value> = Self::captured_dispatch_candidates(&data)?;
        let shadowed_by_proto = data
            .env
            .contains_key_sym(crate::symbol::wk::multi_dispatch_proto_shadows_core());
        let declined_args = shadowed_by_proto.then(|| args.clone());
        let result = self.try_captured_candidates(&dispatcher, &candidates, name, args);
        // The family carries a user `proto sub infix:<op>`, which shadows the
        // core routine (rakudo: only the proto's own candidates exist), so a
        // call none of them takes is `X::Multi::NoMatch`, never the core answer.
        if let (Ok(None), Some(args)) = (&result, declined_args) {
            return Some(Err(self.multi_no_match_error(name, &args)));
        }
        Some(result)
    }
}

/// The only routine of `dispatcher`, a bound family of a built-in operator,
/// when it replaces the operator ([`dispatcher_shadows_core`]).
// Cost: O(c), c = candidates of the family.
pub(super) fn routine_replacing_core(dispatcher: &Value) -> Option<Value> {
    if !dispatcher_shadows_core(dispatcher) {
        return None;
    }
    let ValueView::Sub(data) = dispatcher.view() else {
        return None;
    };
    match <[Value; 1]>::try_from(Interpreter::captured_dispatch_candidates(&data)?) {
        Ok([only]) => Some(only),
        Err(_) => None,
    }
}

/// Whether `dispatcher`, a bound family of a built-in operator, replaces
/// the operator rather than adding to it (`with_proto_shadowing_core`).
// Cost: O(1).
fn dispatcher_shadows_core(dispatcher: &Value) -> bool {
    matches!(dispatcher.view(), ValueView::Sub(data)
        if data.env.contains_key_sym(crate::symbol::wk::multi_dispatch_proto_shadows_core()))
}

impl crate::runtime::module_state::ModuleState {
    /// Whether the operator site is known to run as built in: no import set
    /// in the process binds an operator's candidates (#13906), or this site
    /// already found the operator unbound under the current import-set
    /// generation (#7817). A lookup under a built-in operator fallback answers
    /// differently (`lexical_import_binding`), so it is never memoized.
    // Cost: O(1), three atomic loads.
    #[inline]
    pub(super) fn lex_import_site_known_absent(
        &self,
        code: &CompiledCode,
        chain_idx: u32,
        name_idx: u32,
    ) -> bool {
        !crate::runtime::lexical_operator_import_flag::operator_import_possible()
            || self.lexical_imports.read().operator_sets.is_empty()
            || (self.builtin_op_fallback_depth == 0
                && code.lex_import_sites.operator_absent(
                    code.constants.len(),
                    name_idx as usize,
                    self.lexical_imports.generation(),
                    chain_idx,
                ))
    }
}
