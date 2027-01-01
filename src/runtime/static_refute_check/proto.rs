//! The `proto` a refutable call is judged against first (#24135).
//!
//! rakudo's optimizer binds a call of a multi against the signature of its
//! `proto`, by the rules of an `only` sub. The dispatcher does not repeat the
//! check for a `{*}`-only proto, so a call this pass leaves alone goes to the
//! candidates, whatever the proto's types say.

use crate::ast::{ParamDef, Stmt};
use crate::value::Value;

use super::callees::judgeable_sub;
use super::{Declared, Interpreter, Site, Survey};

/// A `sub` or `proto` declaration, with its scope and its place in source
/// order.
pub(super) struct Routine<'ast> {
    name: &'ast str,
    scope: u32,
    order: u32,
    stmt: &'ast Stmt,
}

/// The `proto` that judges a call.
pub(super) struct Proto<'ast> {
    pub(super) declared: Declared<'ast>,
    /// Its body is `{*}` alone. A proto with a body of its own is no
    /// dispatcher to the optimizer, which then words the refusal by the
    /// candidates.
    pub(super) only_star: bool,
    /// The candidates of the proto's own scope.
    pub(super) candidates: Vec<Declared<'ast>>,
}

impl<'ast> Survey<'ast> {
    /// Record `stmt` when it declares a routine a call by name reaches.
    // Cost: O(1) amortized.
    pub(super) fn note_routine(&mut self, stmt: &'ast Stmt) {
        let (Stmt::SubDecl { name, .. }
        | Stmt::ProtoDecl {
            name,
            is_method: false,
            ..
        }) = stmt
        else {
            return;
        };
        self.routines.push(Routine {
            name: name.as_str(),
            scope: self.scopes.last().copied().unwrap_or(0),
            order: self.order,
            stmt,
        });
    }

    /// The `proto` in whose family the call `site` is, when the unit declares
    /// it: that of the innermost scope around the call which declares one
    /// before the call, or, when none does, of the innermost one that declares
    /// one at all. An `only` sub of the name nearer to the call hides it.
    // Cost: O(d * r), d = nesting depth, r = routines of the unit.
    pub(super) fn unit_proto(&self, site: &Site<'ast>) -> Option<Proto<'ast>> {
        let mut later = None;
        for &scope in site.scopes.iter().rev().chain([&0]) {
            let here = || {
                self.routines
                    .iter()
                    .filter(move |r| r.scope == scope && r.name == site.name)
            };
            if here().any(|r| matches!(r.stmt, Stmt::SubDecl { multi: false, .. })) {
                return None;
            }
            let mut protos = here().filter(|r| matches!(r.stmt, Stmt::ProtoDecl { .. }));
            let Some(proto) = protos.next() else {
                continue;
            };
            if protos.next().is_some() {
                return None;
            }
            let candidates = here()
                .filter_map(|r| judgeable_sub(r.stmt))
                .map(|(_, declared, _)| declared);
            let judged = judgeable_proto(proto.stmt).map(|(declared, only_star)| Proto {
                declared,
                only_star,
                candidates: candidates.collect(),
            });
            if proto.order < site.order {
                return judged;
            }
            later = later.or(judged);
        }
        later
    }

    /// Whether the unit's own scope declares the routine `site` names before
    /// the call.
    // Cost: O(r), r = routines of the unit.
    pub(super) fn declared_in_unit_scope_before(&self, site: &Site<'ast>) -> bool {
        self.routines
            .iter()
            .any(|r| r.scope == 0 && r.name == site.name && r.order < site.order)
    }

    /// Whether a `&name` reference to the `multi` `name` may add candidates to
    /// it.
    // Cost: O(|name|).
    pub(super) fn reference_may_add(&self, name: &str) -> bool {
        self.adds_dispatchees && self.code_refs.contains(name)
    }

    /// Whether the scope `scope` holds every routine of the name `name` the
    /// unit declares, `sub`s and at most one `proto`, and neither the core's candidates nor a
    /// `&name` reference can add to them.
    // Cost: O(r), r = routines of the unit.
    pub(super) fn whole_family(&self, name: &str, scope: u32) -> bool {
        !self.imports
            && !self.reference_may_add(name)
            && !Interpreter::is_builtin_function(name)
            && !crate::builtins::rakudo_candidates::is_core_sub_name(name)
            && !Interpreter::is_test_function_name(name)
            && self
                .routines
                .iter()
                .filter(|r| r.name == name)
                .all(|r| r.scope == scope && !self.is_extended_proto(r.stmt))
            && self
                .routines
                .iter()
                .filter(|r| r.name == name && matches!(r.stmt, Stmt::ProtoDecl { .. }))
                .count()
                <= 1
    }

    /// Whether `stmt` is a `proto` a parse-time `BEGIN` added candidates to.
    // Cost: O(1) expected.
    fn is_extended_proto(&self, stmt: &Stmt) -> bool {
        matches!(stmt, Stmt::ProtoDecl { spans: Some(spans), .. }
            if self.extended_protos.contains(&spans.site.0))
    }

    /// Whether every routine of the name `name` the unit declares is a `multi`
    /// (or it declares none): such a call can still be in the family of a
    /// proto outside the unit.
    // Cost: O(r), r = routines of the unit.
    pub(super) fn only_adds_candidates(&self, name: &str) -> bool {
        let multis = self
            .routines
            .iter()
            .filter(|r| r.name == name)
            .filter(|r| matches!(r.stmt, Stmt::SubDecl { multi: true, .. }))
            .count();
        let methods = self.methods.get(name).copied().unwrap_or(0);
        self.decls.get(name).copied().unwrap_or(0) == multis + methods
    }
}

/// The signature of a `proto` and whether its body is `{*}` alone; `None`
/// when a user trait may have changed it.
// Cost: O(t + p + s), t = traits, p = parameters, s = body statements.
fn judgeable_proto(stmt: &Stmt) -> Option<(Declared<'_>, bool)> {
    let Stmt::ProtoDecl {
        param_defs,
        return_type,
        body,
        custom_traits,
        ..
    } = stmt
    else {
        return None;
    };
    let plain = custom_traits.iter().all(|t| super::callees::is_core_trait(t))
        && super::callees::has_core_param_traits(param_defs);
    plain.then(|| {
        (
            Declared {
                params: std::borrow::Cow::Borrowed(param_defs.as_slice()),
                return_type: return_type.as_deref(),
            },
            crate::runtime::lexical_imports::proto_body_only_dispatches(body),
        )
    })
}

impl Interpreter {
    /// Whether `args` can never bind to a proto with the parameters `params`.
    // Cost: as `only_refutes`.
    pub(super) fn proto_refutes(
        &mut self,
        params: &[ParamDef],
        args: &[Value],
        user_types: &super::args::UnitTypes<'_>,
    ) -> bool {
        self.only_refutes(params, args, user_types)
    }

    /// [`Self::proto_refutes`] by the core types alone, for a call judged as it
    /// runs.
    // Cost: as `only_refutes`.
    pub(crate) fn proto_refutes_literals(&mut self, params: &[ParamDef], args: &[Value]) -> bool {
        let declared = std::collections::HashSet::new();
        self.only_refutes(params, args, &super::args::UnitTypes::none_judged(&declared))
    }
}
