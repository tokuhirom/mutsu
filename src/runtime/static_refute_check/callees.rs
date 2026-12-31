//! Which declaration a refutable call is judged against (#18874): the
//! unit's own `sub` or `multi` candidates ([`callees`]), or the `sub` a
//! nested scope around the call declared ([`Survey::inner_callee`]).

use std::borrow::Cow;
use std::collections::{HashMap, HashSet};

use crate::ast::{Expr, ParamDef, Stmt};
use crate::value::{Value, ValueView};

use super::{Declared, InnerSub, Interpreter, Rules, Site, Survey};

impl<'ast> Survey<'ast> {
    // Cost: O(d), d = nesting depth of the call.
    pub(super) fn push_site(&mut self, name: &'ast str, args: Vec<&'ast Expr>) {
        self.sites.push(Site {
            name,
            args,
            span: self.span,
            scopes: self.scopes.get(1..).unwrap_or_default().to_vec(),
            order: self.order,
        });
    }

    /// Which declaration a call of `site` reaches, when a nested scope
    /// around it declares the name (rakudo's optimizer judges the call
    /// against that one): `Some(None)` when the call cannot be judged (a
    /// `multi` there joins the outer candidates; a declaration that cannot be
    /// judged), `Some(Some(callee))` for one it can judge, `None`
    /// when the call reaches the unit's own declaration. A nested
    /// declaration the call comes before is what the call means only when the
    /// unit has no routine of the name in sight at the call: rakudo resolves
    /// the name where it is written if it can, and at the end of the scope
    /// otherwise, core routines and those around an EVAL aside (#24356).
    // Cost: O(d * i + r), d = nesting depth, i = nested `sub` declarations,
    // r = routines of the unit.
    pub(super) fn inner_callee(
        &self,
        site: &Site<'ast>,
    ) -> Option<Option<Callee<'ast>>> {
        let mut later = None;
        for &scope in site.scopes.iter().rev() {
            let here: Vec<&InnerSub<'ast>> = self
                .inner_subs
                .iter()
                .filter(|sub| sub.scope == scope && sub.name == site.name)
                .collect();
            if here.is_empty() {
                continue;
            }
            let judged = self.judged_family(scope, &here);
            if here.iter().any(|sub| sub.order < site.order) {
                return Some(judged);
            }
            later = later.or(Some(judged));
        }
        let later = later?;
        if !self.imports && !self.declared_in_unit_scope_before(site) {
            return Some(later);
        }
        // Such a `multi` adds candidates to the routine in sight.
        later.is_none().then_some(None)
    }

    /// The callee the declarations `here` of one name in the nested scope
    /// `scope` make up, if it can be judged: one `only` sub, or `multi`
    /// candidates no other declaration of the name adds to. A nested `sub`
    /// with a user trait is not judged (ADR-18874 judges the unit's own).
    // Cost: O(r + c), r = routines of the unit, c = size of `here`.
    fn judged_family(&self, scope: u32, here: &[&InnerSub<'ast>]) -> Option<Callee<'ast>> {
        let judged: Vec<(bool, Declared<'ast>, bool)> = here
            .iter()
            .map(|sub| {
                let (multi, mut declared, traited) = judgeable_sub(sub.stmt)?;
                self.qualify_signature(&sub.package, &mut declared);
                Some((multi, declared, traited))
            })
            .collect::<Option<_>>()?;
        if judged.iter().any(|(_, _, traited)| *traited) {
            return None;
        }
        let rules = match judged.iter().filter(|(multi, _, _)| *multi).count() {
            0 if judged.len() == 1 => Rules::Only,
            multis if multis == judged.len() && self.whole_family(here[0].name, scope) => {
                Rules::Multi
            }
            _ => return None,
        };
        let untraited = vec![false; judged.len()];
        let declared = judged.into_iter().map(|(_, declared, _)| declared);
        Some((rules, declared.collect(), untraited))
    }

    /// Resolve a relative package name where the sub was declared, including
    /// for a call in a nested scope. Keep the spelling if the head is ambiguous.
    fn qualify_signature(&self, package: &str, declared: &mut Declared<'_>) {
        if package.is_empty() || self.qualified_types.is_empty() {
            return;
        }
        for index in 0..declared.params.len() {
            let Some(ty) = declared.params[index].type_constraint.as_deref() else { continue };
            let Some((head, _)) = crate::qualified::split_first(crate::qualified::known_symbol(ty))
            else { continue };
            if self.decls.get(head) != Some(&1) {
                continue;
            }
            let path = crate::qualified::qualified_text(package, ty);
            if self.qualified_types.get(path.as_str()).is_some_and(Option::is_some) {
                declared.params.to_mut()[index].type_constraint = Some(path.to_string());
            }
        }
    }
}

impl Interpreter {
    /// Whether `site` calls a core routine with a number of positionals its
    /// `proto` cannot take, and nothing the unit declares, imports or runs
    /// under (an EVAL's surroundings) can be what the name means.
    // Cost: O(n log b), n = length of the name, b = bytes of the core `proto`
    // table; plus the lookups of the name when the count is refused.
    pub(super) fn core_routine_refused(&mut self, survey: &Survey<'_>, site: &Site<'_>) -> bool {
        crate::builtins::rakudo_protos::proto_arity(site.name)
            .is_some_and(|arity| !arity.takes(site.args.len()))
            && self.names_core_routine(survey, site)
    }

    /// Whether `site` calls a core routine that has no `proto` with a number of
    /// positionals its one signature refuses.
    // Cost: as `core_routine_refused`.
    pub(super) fn core_only_refused(&mut self, survey: &Survey<'_>, site: &Site<'_>) -> bool {
        use crate::builtins::rakudo_protos::{only_signature, routine_arity};
        only_signature(site.name).is_some()
            && routine_arity(site.name).is_some_and(|arity| !arity.takes(site.args.len()))
            && self.names_core_routine(survey, site)
    }

    /// Whether `site` calls `pop`, `shift` or `splice` of the core: their one
    /// candidate binds its first argument to an `@` parameter.
    // Cost: O(1) for another name, else the lookups of the name.
    pub(super) fn core_array_routine(&mut self, survey: &Survey<'_>, site: &Site<'_>) -> bool {
        crate::runtime::listop_functions::array_parameter_signature(site.name).is_some()
            && self.names_core_routine(survey, site)
    }

    /// Whether `site` calls the core's `last`, `next` or `redo` with one
    /// argument.
    // Cost: O(1) for another name, else the lookups of the name.
    pub(super) fn core_loop_control(&mut self, survey: &Survey<'_>, site: &Site<'_>) -> bool {
        matches!(site.name, "last" | "next" | "redo")
            && site.args.len() == 1
            && self.names_core_routine(survey, site)
    }

    /// Whether nothing the unit declares, imports or runs under can be what
    /// the name of `site` means.
    // Cost: O(1) lookups of the name.
    fn names_core_routine(&mut self, survey: &Survey<'_>, site: &Site<'_>) -> bool {
        !survey.imports
            && !survey.decls.contains_key(site.name)
            && self.nothing_outside_declares(site.name)
    }

    /// Whether what the unit runs under declares no routine `name`.
    // Cost: O(1) lookups of the name.
    pub(super) fn nothing_outside_declares(&mut self, name: &str) -> bool {
        self.fn_keys_for_base(name).is_empty() && !self.env.contains_key(&format!("&{name}"))
    }
}

/// Whether a static argument can never bind an `@` parameter: a literal or a
/// type object of a plain scalar type. rakudo leaves a `Bool` to the run time.
// Cost: O(1).
pub(super) fn never_binds_array(arg: &Value) -> bool {
    match arg.view() {
        ValueView::Int(_)
        | ValueView::BigInt(_)
        | ValueView::Num(_)
        | ValueView::Rat(..)
        | ValueView::Str(_)
        | ValueView::Nil => true,
        ValueView::Package(name) if matches!(name.as_str(), "Int" | "Num" | "Rat" | "Str") => true,
        _ => super::containers::sigil_argument(arg).is_some_and(|(role, _)| role != "Positional"),
    }
}

/// Whether a static argument can never be a `Label`: it is neither one nor of a
/// type that a `Label` is too.
// Cost: O(1).
pub(super) fn never_a_label(arg: &Value) -> bool {
    match arg.view() {
        ValueView::Package(name) => {
            !matches!(name.as_str(), "Mu" | "Any" | "Label" | "Junction")
        }
        _ => true,
    }
}

/// Core traits, which leave the signature as written.
const CORE_TRAITS: &[&str] = &["DEPRECATED", "default", "test-assertion", "implementation-detail"];
const CORE_PARAM_TRAITS: &[&str] = &["copy", "rw", "raw", "readonly", "item", "onearg"];

/// Whether the routine trait `name` leaves the signature as written: a core
/// one, or an internal `__` marker.
// Cost: O(1).
pub(super) fn is_core_trait(name: &str) -> bool {
    name.starts_with("__") || CORE_TRAITS.contains(&name)
}

/// Whether every parameter trait is a core one.
// Cost: O(t), t = parameter traits.
pub(super) fn has_core_param_traits(params: &[ParamDef]) -> bool {
    params
        .iter()
        .flat_map(|p| &p.traits)
        .all(|t| CORE_PARAM_TRAITS.contains(&t.as_str()))
}

/// A judged callee: its rules, its candidates' signatures, and for each
/// candidate whether it has a user trait, whose refutations are conditional
/// (ADR-18874).
pub(super) type Callee<'ast> = (Rules, Vec<Declared<'ast>>, Vec<bool>);

/// The callees the pass judges, by name: an `only` sub declared once at the
/// unit's top level, or the unit's top-level `multi` candidates (with their
/// `proto`, if any) when the name is declared nowhere else; never a name
/// written as `&name`, nor one whose `proto` a parse-time `BEGIN` added
/// candidates to (`extended`, by the declaration's site): the unit's tree no
/// longer shows that `BEGIN` (#20895).
// Cost: O(s), s = top-level statements.
pub(super) fn callees<'ast>(
    stmts: &'ast [Stmt],
    survey: &Survey<'_>,
    extended: &dyn Fn(u64) -> bool,
) -> HashMap<&'ast str, Callee<'ast>> {
    let mut found: HashMap<&str, Callee<'_>> = HashMap::new();
    let mut protos: HashMap<&str, usize> = HashMap::new();
    let mut unjudged: HashSet<&str> = HashSet::new();
    for stmt in stmts {
        match stmt {
            Stmt::SubDecl { name, .. } => {
                let Some((multi, declared, traited)) = judgeable_sub(stmt) else {
                    unjudged.insert(name.as_str());
                    continue;
                };
                let rules = if multi { Rules::Multi } else { Rules::Only };
                let entry = found
                    .entry(name.as_str())
                    .or_insert((rules, Vec::new(), Vec::new()));
                if entry.0 != rules {
                    entry.1.clear();
                    entry.2.clear();
                    entry.0 = Rules::Only;
                    continue;
                }
                entry.1.push(declared);
                entry.2.push(traited);
            }
            Stmt::ProtoDecl { name, spans, .. } => {
                if spans.as_ref().is_some_and(|spans| extended(spans.site.0)) {
                    unjudged.insert(name.as_str());
                }
                *protos.entry(name.as_str()).or_insert(0) += 1;
            }
            _ => {}
        }
    }
    found.retain(|name, (rules, candidates, _)| {
        if unjudged.contains(name) {
            return false;
        }
        let protos = protos.get(name).copied().unwrap_or(0);
        let declared = survey.decls.get(*name).copied().unwrap_or(0);
        // A `multi` adds to the candidates a core routine of the same name
        // already has (`multi min(Int $a)`), which the unit does not show.
        let whole = match rules {
            Rules::Only => candidates.len() == 1 && protos == 0,
            Rules::Multi => {
                !candidates.is_empty()
                    && protos <= 1
                    && !survey.imports
                    && !survey.reference_may_add(name)
                    && !Interpreter::is_builtin_function(name)
                    && !crate::builtins::rakudo_candidates::is_core_sub_name(name)
                    && !Interpreter::is_test_function_name(name)
            }
            Rules::Proto
            | Rules::Core
            | Rules::CoreOnly
            | Rules::CoreArray
            | Rules::LoopControl => false,
        };
        // The unit's own declarations: every declaration of the name, less
        // the `sub`s in nested scopes (judged per call, `Survey::inner_callee`)
        // and the methods (which no call by name reaches).
        let nested = survey.inner_subs.iter().filter(|sub| sub.name == *name).count()
            + survey.methods.get(*name).copied().unwrap_or(0);
        whole
            && declared.checked_sub(nested) == Some(candidates.len() + protos)
            && !survey.code_vars.contains(*name)
    });
    found
}

/// The parameters a routine is judged by: the written ones, or those its
/// placeholders (`$^a`, `$:b`) and its reads of `@_` and `%_` stand for.
// Cost: O(1), or O(n) without a written signature, n = size of `body`.
fn judged_params<'ast>(
    names: &[String],
    defs: &'ast [ParamDef],
    body: &[Stmt],
) -> Cow<'ast, [ParamDef]> {
    if !defs.is_empty() {
        Cow::Borrowed(defs)
    } else if !names.is_empty() {
        Cow::Owned(crate::ast::placeholder_params(names, false))
    } else {
        Cow::Owned(crate::ast::implicit_slurpy_params(body))
    }
}

/// A `sub` declaration the pass can judge, as whether it is a `multi`, its
/// signature, and whether it has a user trait: a plain name, one signature,
/// and only core parameter traits. A user trait runs at BEGIN time and can
/// rewrite the signature, so a refutation of such a callee stands only if it
/// did not (ADR-18874); `__` traits are mutsu's internal markers. A user
/// parameter trait (Deps' `is injected`, which makes its parameter optional)
/// is not judged at all.
// Cost: O(t + p + n), t = traits, p = parameters, n = size of the body of a
// routine without a written signature.
pub(super) fn judgeable_sub(stmt: &Stmt) -> Option<(bool, Declared<'_>, bool)> {
    let Stmt::SubDecl {
        name_expr: None,
        params,
        param_defs,
        return_type,
        signature_alternates,
        multi,
        custom_traits,
        body,
        ..
    } = stmt
    else {
        return None;
    };
    let plain = signature_alternates.is_empty() && has_core_param_traits(param_defs);
    let traited = custom_traits.iter().any(|(t, _)| !is_core_trait(t));
    plain.then_some({
        let declared = Declared {
            params: judged_params(params, param_defs, body),
            return_type: return_type.as_deref(),
        };
        (*multi, declared, traited)
    })
}
