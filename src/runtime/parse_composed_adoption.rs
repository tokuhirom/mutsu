//! The unit's adoption of a package the parse composed when it closed it
//! (ADR-19959 §2.2).
//!
//! The parse-time compose compiled the package's methods on their own,
//! outside every scope of the unit: a method there resolves an operator or a
//! routine the enclosing block declares by name only, and misses it (a
//! block's `sub infix:«>»`, #20165). The unit's own compile compiled the same
//! methods in place, in the block's scope. Adopting the package, the unit
//! installs those bodies into the package's methods. The methods keep their
//! identity (the routine cells a slang's action worked on); only their code is
//! the unit's.

use super::*;

/// A `multi` sub a role body declares.
struct RoleMulti {
    name: Symbol,
    /// The fingerprint its candidate is registered with.
    fingerprint: u64,
    /// The same without the marks `twin_routines` puts at the head of the body.
    source: u64,
}

/// The `multi` sub the statement `op` of a role body declares, unless it is
/// exported.
// Cost: O(n), n = size of the declaration.
fn role_multi(op: &crate::opcode::DeferredBodyOp) -> Option<RoleMulti> {
    let Stmt::SubDecl {
        name,
        multi: true,
        is_export: false,
        name_expr: None,
        params,
        param_defs,
        body,
        ..
    } = &op.raw
    else {
        return None;
    };
    let marks = body
        .iter()
        .take_while(
            |stmt| matches!(stmt, Stmt::SetLine(_, span) if *span == crate::ast::SrcSpan::NONE),
        )
        .count();
    let fingerprint = |body| crate::ast::function_body_fingerprint(params, param_defs, body);
    Some(RoleMulti {
        name: *name,
        fingerprint: fingerprint(body),
        source: fingerprint(&body[marks..]),
    })
}

/// The sites of the method terms (`my $m = method m { 5 }`) in a role body,
/// in the order they are written.
// Cost: O(n), n = size of the statements.
fn method_term_sites(ops: &[crate::opcode::DeferredBodyOp]) -> Vec<Symbol> {
    use crate::ast_visit::Visit;
    struct Sites(Vec<Symbol>);
    impl<'ast> Visit<'ast> for Sites {
        fn visit_expr(&mut self, expr: &'ast crate::ast::Expr) {
            if let crate::ast::Expr::DoStmt(stmt) = expr
                && let Stmt::MethodDecl {
                    value_prototype: Some(site),
                    ..
                } = stmt.as_ref()
            {
                self.0.push(*site);
            }
            crate::ast_visit::walk_expr(self, expr);
        }
    }
    let mut sites = Sites(Vec::new());
    for op in ops {
        sites.visit_stmt(&op.raw);
    }
    sites.0
}

impl Interpreter {
    /// Replace the parse-composed role's method bodies with the unit's own
    /// compiled bodies, while retaining the role and method identities that a
    /// following BEGIN may already have observed.
    // Cost: O(d * c * m), d = declared methods, c = role candidates, m = methods per candidate.
    /// Give the role `role` (the one with `role_id`), which the program's
    /// parse registered, the deferred body the unit compiled in place
    /// (#20911): a composition at run time runs it over the unit's frame.
    /// The methods the parse registered for the body's method terms are found
    /// from the unit's terms too.
    // Cost: O(e + c * b), e = the scope's names, c = the role's candidates,
    // b = the size of the body's statements.
    pub(crate) fn adopt_unit_compiled_role_body(
        &mut self,
        role: &str,
        role_id: u64,
        deferred_body_ops: &[crate::opcode::DeferredBodyOp],
    ) {
        // The names the body reaches that the composing scope lacks are
        // this scope's (`finish_role_registration`), not the parse's.
        let captured_env = self.env.flattened().capture_view();
        let adopt = |def: &mut crate::runtime::RoleDef| {
            def.deferred_body = deferred_body_ops.into();
            def.captured_env = Some(captured_env.clone());
        };
        let sites = method_term_sites(deferred_body_ops);
        let mut registry = self.types.registry_mut();
        if !sites.is_empty() {
            let single = registry.roles.get(role).map(|def| &**def);
            let candidates = registry.role_candidates.get(role);
            let of_parse =
                single
                    .into_iter()
                    .chain(candidates.into_iter().flat_map(|candidates| {
                        candidates.iter().map(|candidate| &candidate.role_def)
                    }))
                    .find(|def| def.role_id == role_id)
                    .map(|def| method_term_sites(&def.deferred_body))
                    .unwrap_or_default();
            if let Some(prototypes) = registry
                .method_value_prototypes
                .get_mut(&Symbol::intern(role))
            {
                for (earlier, site) in of_parse.iter().zip(&sites) {
                    if let Some(prototype) = prototypes.get(earlier).cloned() {
                        prototypes.insert(*site, prototype);
                    }
                }
            }
        }
        if let Some(def) = registry.roles.get_mut(role)
            && def.role_id == role_id
        {
            adopt(def);
        }
        if let Some(candidates) = registry.role_candidates.get_mut(role) {
            for candidate in candidates.iter_mut() {
                if candidate.role_def.role_id == role_id {
                    adopt(&mut candidate.role_def);
                }
            }
        }
    }

    /// Take back the `multi` subs an earlier registration of a role
    /// declaration (the parse's, or the hoisted one) declared in `role`, when
    /// `ops`, the body as this registration has it, gives them other
    /// fingerprints. Whether it took any.
    ///
    /// A routine an `EVAL`'d unit declares in a block carries its unit's mark
    /// (`twin_routines`), which the earlier registration's copy lacks: the two
    /// would stand as two candidates, and every call be ambiguous (#24148).
    /// An exported one stays, with the identity its importers hold.
    // Cost: O(b) with no such `multi`; else O(n + m * m + m * k), b = the
    // body's statements, n = the size of its m `multi`s, k = the keys of a name.
    pub(crate) fn drop_superseded_role_multis(
        &mut self,
        role: &str,
        ops: &[crate::opcode::DeferredBodyOp],
    ) -> bool {
        let current: Vec<_> = ops.iter().filter_map(role_multi).collect();
        if current.is_empty() {
            return false;
        }
        let superseded: Vec<_> = match self.types.registry().roles.get(role) {
            Some(def) => def
                .deferred_body
                .iter()
                .filter_map(role_multi)
                .filter(|earlier| {
                    current.iter().any(|now| {
                        now.name == earlier.name
                            && now.source == earlier.source
                            && now.fingerprint != earlier.fingerprint
                    })
                })
                .collect(),
            None => return false,
        };
        let package = Symbol::intern(role);
        let mut removed = Vec::new();
        for earlier in superseded {
            for key in self.fn_keys_for_base(earlier.name.as_str()).iter() {
                let is_earlier = self.types.routines().functions.get(key).is_some_and(|def| {
                    def.package == package && def.body_fingerprint() == earlier.fingerprint
                });
                if is_earlier {
                    self.types.routines_mut().functions_mut().remove(key);
                    removed.push(*key);
                }
            }
        }
        if removed.is_empty() {
            return false;
        }
        self.invalidate_fn_resolution_changing_keys(removed);
        true
    }

    /// [`Self::drop_superseded_role_multis`] for a role the program's parse
    /// registered, which the unit does not register again: declare the unit's
    /// `multi`s in their place.
    // Cost: as `drop_superseded_role_multis`, plus registering what it took.
    pub(crate) fn redeclare_parse_composed_role_multis(
        &mut self,
        role: &str,
        ops: &[crate::opcode::DeferredBodyOp],
    ) -> Result<(), RuntimeError> {
        if !self.drop_superseded_role_multis(role, ops) {
            return Ok(());
        }
        let multis: Vec<_> = ops
            .iter()
            .filter(|op| role_multi(op).is_some())
            .cloned()
            .collect();
        self.register_role_body_exported_subs(role, &multis, false)
    }

    /// Install into the methods of `class`, a package the parse composed,
    /// the bodies the unit's compile compiled for its declaration
    /// (`method_decls`, keyed into `compiled_fns`). A method is matched by
    /// name and signature; one the unit compiled no body for keeps its own.
    /// Whether any body was installed.
    // Cost: O(d * m * t), d = the declaration's methods, m = the candidates of
    // a method name (one unless it is a `multi`), t = the candidates taken.
    pub(crate) fn adopt_unit_compiled_methods(
        &mut self,
        class: &str,
        method_decls: &[crate::opcode::CompiledMethodDecl],
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> bool {
        let compiled: Vec<(
            Symbol,
            bool,
            std::sync::Arc<crate::opcode::CompiledFunction>,
        )> = method_decls
            .iter()
            .filter(|decl| decl.name_expr.is_none())
            .filter_map(|decl| {
                let key = decl.compiled_routine_key?;
                Some((
                    decl.name,
                    decl.is_private,
                    std::sync::Arc::clone(compiled_fns.get(&key)?),
                ))
            })
            .collect();
        if compiled.is_empty() {
            return false;
        }
        let owner = Symbol::intern(class);
        let mut installed = false;
        // The readonly bindings of the scope the unit declares it in (a
        // loop's `-> $alias`), which a body there may not assign; the
        // parse-time compose saw none.
        let readonly = self.lexicals.capture_declaring_readonly_state();
        // The candidates already given a body, by name and index: a `multi`
        // may declare two candidates of one signature (one `is default`),
        // which take the unit's bodies in declaration order.
        let mut taken: Vec<(Symbol, usize)> = Vec::new();
        let mut registry = self.types.registry_mut();
        for (name, is_private, function) in &compiled {
            let Some(defs) = registry.user_methods_mut(owner, *name) else {
                continue;
            };
            // The candidate the composed declaration registered with this
            // signature (a `multi` has several), in the same namespace: a
            // private `!m` and a public `m` share the name.
            let signature = unpinned_signature(&function.param_defs);
            let Some((index, def)) = defs.iter_mut().enumerate().find(|(index, def)| {
                def.role_origin.is_none()
                    && def.is_private == *is_private
                    && !taken.contains(&(*name, *index))
                    && signature == unpinned_signature(&def.param_defs)
            }) else {
                continue;
            };
            taken.push((*name, index));
            adopt_pinned_types(&mut def.param_defs, &function.param_defs);
            def.compiled_code = Some(std::sync::Arc::clone(&function.code));
            def.compiled_fns = function.compiled_fns.clone();
            def.captured_readonly = Some(readonly.clone());
            installed = true;
        }
        installed
    }
}

impl crate::runtime::type_state::TypeState {
    pub(crate) fn adopt_unit_compiled_role_methods(
        &mut self,
        role: &str,
        role_id: u64,
        role_index: usize,
        method_decls: &[crate::opcode::CompiledMethodDecl],
        compiled_fns: &crate::opcode::CompiledFns,
    ) -> bool {
        let compiled: Vec<_> = method_decls
            .iter()
            .filter(|decl| decl.name_expr.is_none())
            .filter_map(|decl| {
                Some((
                    decl.name.as_str().to_string(),
                    decl.is_private,
                    std::sync::Arc::clone(compiled_fns.get(&decl.compiled_routine_key?)?),
                ))
            })
            .collect();
        let install = |role_def: &mut crate::runtime::RoleDef| {
            let mut taken = Vec::new();
            let mut installed = false;
            for (name, is_private, function) in &compiled {
                let Some(defs) = role_def.methods.get_mut(name) else {
                    continue;
                };
                let signature = unpinned_signature(&function.param_defs);
                let Some((index, def)) = defs.iter_mut().enumerate().find(|(index, def)| {
                    def.role_origin.is_none()
                        && def.is_private == *is_private
                        && !taken.contains(&(name, *index))
                        && signature == unpinned_signature(&def.param_defs)
                }) else {
                    continue;
                };
                taken.push((name, index));
                adopt_pinned_types(&mut def.param_defs, &function.param_defs);
                def.compiled_code = Some(std::sync::Arc::clone(&function.code));
                def.compiled_fns = function.compiled_fns.clone();
                installed = true;
            }
            installed
        };
        let mut registry = self.registry_mut();
        let mut installed = registry
            .roles
            .get_mut(role)
            .is_some_and(|def| def.role_id == role_id && install(def));
        if let Some(candidates) = registry.role_candidates.get_mut(role) {
            for candidate in candidates.iter_mut() {
                if candidate.role_def.role_id == role_id {
                    installed |= install(&mut candidate.role_def);
                }
            }
            // The parse registered this candidate before the unit ran. If
            // the unit's other declarations register, restore the candidate's
            // written position. The unit may have hoisted later roles already,
            // so simply moving this one to the end loses source order.
            if let Some(index) = candidates
                .iter()
                .position(|candidate| candidate.role_def.role_id == role_id)
                && index != role_index
            {
                let candidate = candidates.remove(index);
                let position = role_index.min(candidates.len());
                candidates.insert(position, candidate);
            }
        }
        installed
    }
}

/// The signature `params`, without the `CORE::` the parser puts before a core
/// type's name that a later `my` type takes over: the parse composed the
/// package before it saw that declaration.
// Cost: O(n), n = size of the signature.
fn unpinned_signature(params: &[crate::ast::ParamDef]) -> String {
    format!("{params:?}").replace("CORE::", "")
}

/// Give the composed `params` the types of the unit's own signature `written`,
/// which `unpinned_signature` found equal, when it pins one (#24407).
// Cost: O(p), p = parameters; a clone of the signature when it pins a type.
fn adopt_pinned_types(
    params: &mut std::sync::Arc<Vec<crate::ast::ParamDef>>,
    written: &[crate::ast::ParamDef],
) {
    let pins = |pd: &crate::ast::ParamDef| {
        pd.type_constraint
            .as_deref()
            .is_some_and(|ty| ty.contains("CORE::"))
    };
    if written.iter().any(pins) && !params.iter().any(pins) {
        *params = std::sync::Arc::new(written.to_vec());
    }
}
