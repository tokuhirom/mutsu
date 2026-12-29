//! The arguments the CHECK-time refutation pass can judge: literals, core
//! type objects and variables declared once with a core type.

use std::collections::{HashMap, HashSet};

use crate::ast::{CallArg, Expr, ParamDef, Stmt};
use crate::value::Value;

use super::Survey;
use super::containers::{sigil_arg, sigil_shaped};

/// The static value of a call argument, when it is one a refutation can be
/// judged on: a literal (`Int`, `Num`, `Rat`, `Str`, `Nil`), a core
/// type object, a type of the unit whose header says what it is a kind of, or a
/// variable `typed_vars` gives one
/// of these types, which stands for its type object (every value it can hold is
/// of that type).
/// So does a variable whose sigil is not `$` ([`super::containers`]), and,
/// when `core_subs`, a core routine (`&say`).
/// `None` for anything else: `True` is a name, which rakudo leaves to the run
/// time.
// Cost: O(1); O(a) for a type of the unit, a = its ancestors.
pub(super) fn static_arg(
    arg: &Expr,
    typed_vars: &HashMap<&str, &str>,
    survey: &Survey<'_>,
    core_subs: bool,
) -> Option<Value> {
    let type_object = |name: &str| {
        core_type_object(name).or_else(|| {
            survey
                .is_judged_type(name)
                .then(|| Value::package(crate::symbol::Symbol::intern(name)))
        })
    };
    match arg {
        Expr::Literal(value)
            if matches!(
                value.view(),
                crate::ast::LitView::Int(_)
                    | crate::ast::LitView::BigInt(_)
                    | crate::ast::LitView::Num(_)
                    | crate::ast::LitView::Rat(..)
                    | crate::ast::LitView::Str(_)
                    | crate::ast::LitView::Nil
            ) =>
        {
            Some(crate::value::Value::from(value.clone()))
        }
        // What it interpolates is not known, but it makes a `Str`.
        Expr::StringInterpolation(_) => core_type_object("Str"),
        // A core type object (`f(Str)`); a smiley (`Int:D`) is a run-time check.
        Expr::BareWord(name) => type_object(name),
        Expr::Var(name) => typed_vars
            .get(name.as_str())
            .and_then(|ty| type_object(ty).or_else(|| native_type_object(ty))),
        Expr::Grouped(inner) => sigil_arg(inner.peel_parens(), survey, core_subs),
        _ => sigil_arg(arg, survey, core_subs),
    }
}

/// The type object of the native type `name`, which stands for a value of a
/// variable of that type.
// Cost: O(t), t = length of the name.
fn native_type_object(name: &str) -> Option<Value> {
    crate::native_types::is_native_type_name(name)
        .then(|| Value::package(crate::symbol::Symbol::intern(name)))
}

/// What the type `decl` declares is written to be a kind of, when that is all
/// in its header: the parents and roles of a class, `Int` for an enum of plain
/// words, nothing for a role or a module. `None` when a trait, a `repr` or the
/// body has a say.
// Cost: O(p + b), p = parents, b = statements of a role's body.
pub(super) fn written_kinds(decl: &Stmt) -> Option<Vec<&str>> {
    let (name, kinds) = match decl {
        Stmt::ClassDecl {
            name,
            name_expr: None,
            parents,
            hidden_parents,
            does_parents,
            body_parents,
            repr: None,
            custom_traits,
            is_native: false,
            is_grammar,
            ..
        } if hidden_parents.is_empty() && body_parents.is_empty() && custom_traits.is_empty() => {
            let grammar = (*is_grammar && parents.is_empty()).then_some("Grammar");
            let written = parents.iter().chain(does_parents).map(String::as_str);
            (name, written.chain(grammar).collect())
        }
        Stmt::RoleDecl {
            name,
            type_params,
            body,
            custom_traits,
            ..
        } if type_params.is_empty()
            && custom_traits.is_empty()
            && !body.iter().any(|stmt| matches!(stmt, Stmt::DoesDecl { .. })) =>
        {
            (name, Vec::new())
        }
        Stmt::EnumDecl {
            name,
            variants,
            base_type: None,
            roles,
            custom_traits,
            ..
        } if roles.is_empty()
            && custom_traits.is_empty() =>
        {
            (name, vec![enum_value_type(variants)?])
        }
        Stmt::Package {
            name,
            custom_traits,
            ..
        } if custom_traits.is_empty() => (name, Vec::new()),
        _ => return None,
    };
    (!name.is_empty() && !crate::known_types::is_known_type_constraint(name.as_str()))
        .then_some(kinds)
}

/// The one type of an enum's values, when they are all plain words or all
/// literals of that type.
// Cost: O(v), v = variants.
fn enum_value_type(variants: &[(String, Option<Expr>)]) -> Option<&'static str> {
    let type_of = |value: &Option<Expr>| match value {
        None => Some("Int"),
        Some(value) => match value.peel_parens() {
            Expr::Literal(value) | Expr::LiteralSrc(value, _) => match value.view() {
                crate::ast::LitView::Int(_) => Some("Int"),
                crate::ast::LitView::Str(_) => Some("Str"),
                crate::ast::LitView::Num(_) => Some("Num"),
                crate::ast::LitView::Rat(..) => Some("Rat"),
                _ => None,
            },
            _ => None,
        },
    };
    let mut types = variants.iter().map(|(_, value)| type_of(value));
    let first = types.next()??;
    types.all(|ty| ty == Some(first)).then_some(first)
}

/// The types a parameter of the unit's can be judged by.
pub(super) struct UnitTypes<'a> {
    /// Every name the unit declares as a type.
    pub(super) declared: &'a HashSet<String>,
    /// The judged ones ([`Survey::kinds_of`]), with what each is a kind of,
    /// itself first.
    kinds: HashMap<&'a str, Vec<Value>>,
    /// The roles with type parameters, declared once.
    generic_roles: HashSet<&'a str>,
    /// Every role.
    roles: HashSet<&'a str>,
    /// The types judged that a package of the unit holds, by their qualified
    /// name (`M::C`), with their own.
    qualified: HashMap<&'a str, (&'a str, Vec<Value>)>,
}

impl<'a> UnitTypes<'a> {
    /// The names `declared`, none of them judged.
    // Cost: O(1).
    pub(super) fn none_judged(declared: &'a HashSet<String>) -> Self {
        UnitTypes {
            declared,
            kinds: HashMap::new(),
            generic_roles: HashSet::new(),
            roles: HashSet::new(),
            qualified: HashMap::new(),
        }
    }

    /// What the unit's type `name` is a kind of besides itself, when it is
    /// judged.
    // Cost: O(1).
    pub(super) fn parents_of(&self, name: &str) -> Option<&[Value]> {
        self.kinds.get(name).map(|kinds| &kinds[1..])
    }

    /// Whether the type written `ty` is a role, by its own or its qualified
    /// name.
    // Cost: O(t), t = length of `ty`.
    pub(super) fn is_role(&self, ty: &str) -> bool {
        let ty = ty.split('[').next().unwrap_or(ty);
        self.roles.contains(ty)
            || self.qualified.get(ty).is_some_and(|(own, _)| self.roles.contains(own))
    }

    /// The own name of the type written `ty`, and what it is a kind of besides
    /// itself, when it is judged: a type by its own or its qualified name
    /// (`C`, `M::C`), or a role with type parameters (`R`, `R[Int]`).
    // Cost: O(t), t = length of `ty`.
    pub(super) fn written_type<'t>(&'t self, ty: &'t str) -> Option<(&'t str, &'t [Value])> {
        if self.generic_roles.contains(ty.split('[').next()?) {
            return Some((ty, &[]));
        }
        if let Some((own, kinds)) = self.qualified.get(ty) {
            return Some((own, &kinds[1..]));
        }
        Some((ty, self.parents_of(ty)?))
    }
}

/// How many written parents deep a type of the unit is followed.
const KIND_DEPTH: usize = 16;

impl Survey<'_> {
    /// The types of the unit that a parameter's argument is judged by: none
    /// when the unit augments a type, which can give a core type a role of
    /// its own.
    // Cost: O(t * a), t = types of the unit, a = ancestors of one.
    pub(super) fn judged_types(&self) -> UnitTypes<'_> {
        if self.augments {
            return UnitTypes::none_judged(&self.type_decls);
        }
        let kinds = self
            .unit_types
            .keys()
            .filter_map(|name| Some((*name, self.kinds_of(name, KIND_DEPTH)?)))
            .collect();
        let once = |name: &&str| self.decls.get(*name) == Some(&1);
        UnitTypes {
            declared: &self.type_decls,
            kinds,
            roles: self.roles.iter().copied().collect(),
            generic_roles: self.generic_roles.iter().copied().filter(once).collect(),
            qualified: self
                .qualified_types
                .iter()
                .filter_map(|(path, entry)| {
                    let (name, stmt) = (*entry)?;
                    let written = written_kinds(stmt)?;
                    let kinds = self.header_kinds(name, &written, KIND_DEPTH)?;
                    Some((path.as_str(), (name, kinds)))
                })
                .collect(),
        }
    }

    /// Whether the unit's type `name` is judged ([`Self::kinds_of`]).
    // Cost: as `kinds_of`.
    fn is_judged_type(&self, name: &str) -> bool {
        self.kinds_of(name, KIND_DEPTH).is_some()
    }

    /// The type objects the unit's type `name`, declared once, is a kind of:
    /// itself and what it inherits. A parameter that takes none of them does
    /// not take the type. `None` when that is not all written down.
    // Cost: O(a), a = its ancestors.
    fn kinds_of(&self, name: &str, depth: usize) -> Option<Vec<Value>> {
        let written = self.unit_types.get(name)?.as_ref()?;
        if depth == 0 || self.decls.get(name) != Some(&1) {
            return None;
        }
        self.header_kinds(name, written, depth)
    }

    /// A unique qualified path identifies a header even when several
    /// packages declare the same short name. Parents still need unique names.
    fn header_kinds(&self, name: &str, written: &[&str], depth: usize) -> Option<Vec<Value>> {
        let mut kinds = vec![Value::package(crate::symbol::Symbol::intern(name))];
        for parent in written {
            if self.type_decls.contains(*parent) {
                kinds.extend(self.kinds_of(parent, depth - 1)?);
            } else {
                kinds.push(core_type_object(parent)?);
            }
        }
        Some(kinds)
    }

    /// The argument lists `args` stands for, one for each combination of what
    /// its types are kinds of; a call is refuted when every one is. `None` for
    /// a type object that the unit declares and that is not judged, and for
    /// more than a few combinations.
    // Cost: O(c * a), c = combinations, a = arguments.
    pub(super) fn argument_lists(&self, args: &[Value]) -> Option<Vec<Vec<Value>>> {
        const MOST: usize = 32;
        let mut lists: Vec<Vec<Value>> = vec![Vec::with_capacity(args.len())];
        for arg in args {
            let kinds = match arg.view() {
                crate::value::ValueView::Package(name)
                    if self.decls.contains_key(name.as_str()) =>
                {
                    self.kinds_of(name.as_str(), KIND_DEPTH)?
                }
                _ => vec![arg.clone()],
            };
            if lists.len() * kinds.len() > MOST {
                return None;
            }
            lists = lists
                .iter()
                .flat_map(|list| {
                    kinds.iter().map(move |kind| {
                        let mut list = list.clone();
                        list.push(kind.clone());
                        list
                    })
                })
                .collect();
        }
        Some(lists)
    }
}

/// The type object of the core type `name`, unless it is a smiley or native.
// Cost: O(1).
pub(super) fn core_type_object(name: &str) -> Option<Value> {
    (!name.contains(':')
        && crate::known_types::is_known_type_constraint(name)
        && !crate::native_types::is_native_type_name(name))
    .then(|| Value::package(crate::symbol::Symbol::intern(name)))
}

/// Whether `arg` can be a static argument at all (its value or type is
/// decided once the unit's declarations are known).
// Cost: O(1).
fn static_shaped(arg: &Expr) -> bool {
    matches!(
        arg,
        Expr::Literal(_) | Expr::BareWord(_) | Expr::Var(_) | Expr::StringInterpolation(_)
    ) || sigil_shaped(arg.peel_parens())
}

/// Whether `arg` is the line marker the parser adds to a call (not an argument).
// Cost: O(1).
fn is_callsite_marker(arg: &Expr) -> bool {
    matches!(arg, Expr::Binary { left, op: crate::token_kind::TokenKind::FatArrow, .. }
        if matches!(left.as_ref(), Expr::Literal(key)
            if matches!(key.view(), crate::ast::LitView::Str(key)
                if key == crate::parser::TEST_CALLSITE_LINE_KEY)))
}

// Cost: O(a), a = arguments.
pub(super) fn static_expr_args(args: &[Expr]) -> Option<Vec<&Expr>> {
    args.iter()
        .filter(|arg| !is_callsite_marker(arg))
        .map(|arg| static_shaped(arg).then_some(arg))
        .collect()
}

// Cost: O(a), a = arguments.
pub(super) fn static_call_args(args: &[CallArg]) -> Option<Vec<&Expr>> {
    args.iter()
        .filter_map(|arg| match arg {
            CallArg::Named { name, .. } if name == crate::parser::TEST_CALLSITE_LINE_KEY => None,
            CallArg::Positional(expr) if is_callsite_marker(expr) => None,
            CallArg::Positional(expr) => Some(static_shaped(expr).then_some(expr)),
            _ => Some(None),
        })
        .collect()
}

/// The type a scalar declaration gives its variable, when the variable is
/// one an argument can be judged by: a named `my`/`our`/`state` scalar
/// (`my Str $s`) at any depth. Its name and type; `Str:D` holds only `Str`s
/// too. A dynamic or twigilled variable, the topic and an anonymous one are
/// not.
// Cost: O(t), t = length of the name and type.
pub(super) fn typed_var_decl(stmt: &Stmt) -> Option<(&str, &str)> {
    match stmt {
        Stmt::VarDecl {
            name,
            type_constraint: Some(ty),
            anonymous: false,
            is_dynamic: false,
            ..
        } => typed_scalar(name, ty),
        _ => None,
    }
}

/// The type a scalar parameter gives its variable inside the routine or
/// block body (`sub g(Str $s)`), as [`typed_var_decl`] does for a variable:
/// a value bound to it, or assigned to it later, is of that type. A
/// sigilless parameter is a term, not a variable.
// Cost: O(t), t = length of the name and type.
pub(super) fn typed_param(param: &ParamDef) -> Option<(&str, &str)> {
    if param.sigilless || param.slurpy || param.double_slurpy {
        return None;
    }
    typed_scalar(&param.name, param.type_constraint.as_deref()?)
}

// Cost: O(t), t = length of the name and type.
fn typed_scalar<'a>(name: &'a str, ty: &'a str) -> Option<(&'a str, &'a str)> {
    let plain = name != "_"
        && name
            .chars()
            .next()
            .is_some_and(|c| c.is_alphabetic() || c == '_');
    plain.then(|| (name, ty.strip_suffix(":D").unwrap_or(ty)))
}

/// The typed scalars the survey found ([`typed_var_decl`], [`typed_param`]),
/// by name, when the name is declared nowhere else in the unit: every use of
/// it then reads that variable, whose values are all of its type. A parameter
/// typed by a `subset` of the unit is of the type the subset is made of; a
/// variable typed by one is left to the run-time check, as in rakudo.
// Cost: O(v * d), v = typed declarations, d = subsets under one type.
pub(super) fn typed_vars<'ast>(survey: &Survey<'ast>) -> HashMap<&'ast str, &'ast str> {
    survey
        .typed
        .iter()
        .filter(|(name, _)| survey.var_decls.get(*name) == Some(&1))
        .map(|&(name, ty)| match survey.typed_params.contains(name) {
            true => (name, survey.nominal_type(ty)),
            false => (name, ty),
        })
        .collect()
}
