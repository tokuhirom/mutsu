//! The rules by which rakudo's optimizer decides that a call never binds.
//!
//! An `only` sub's parameters are walked from left to right. The first one
//! that refuses its argument refutes the call; the first one the optimizer
//! does not judge (a coercion, `:D`/`:U`, `is rw`, a default, `&f`, a native
//! type, a slurpy) leaves the whole call to the binder, whatever comes after
//! it. A multi is refuted when every candidate is, each judged as a whole.

use crate::ast::ParamDef;
use crate::value::{Value, ValueView};

use super::Interpreter;
use super::args::UnitTypes;
use super::containers::sigil_argument;
use crate::runtime::types::param_display_name;

/// Which of rakudo's static checks judges a callee: an `only` sub's, a
/// multi's, which tries every candidate as the dispatcher would, or a core
/// routine's.
#[derive(Clone, Copy, PartialEq, Eq)]
pub(super) enum Rules {
    Only,
    Multi,
    /// The `{*}`-only `proto` of a family (`proto`).
    Proto,
    /// A core routine's `proto`, by the number of positionals alone.
    Core,
    /// A core routine without a `proto`, by the number of positionals alone.
    CoreOnly,
    /// A core routine whose one candidate starts with an `@` parameter, by
    /// the type of its first argument.
    CoreArray,
    /// `last`, `next` and `redo`, whose candidates take nothing or a `Label`.
    LoopControl,
}

/// What a parameter's nominal type says about a static argument.
#[derive(Clone, Copy, PartialEq, Eq)]
enum Fit {
    /// It takes the argument, or its type is not known here.
    Fits,
    /// It can never take it.
    Never,
    /// A type object of a supertype (`f(Cool)` for `Int $x`) may stand for a
    /// value that binds: the binder decides the call (#10944).
    Unsure,
}

/// `*@a`, `+@a` and `|c` take any number of positionals.
fn takes_many(param: &ParamDef) -> bool {
    param.slurpy || param.onearg
}

/// Whether `param` takes named arguments only (`*%h`; `double_slurpy` is
/// `**@a`).
fn slurps_named(param: &ParamDef) -> bool {
    param.slurpy && param.name.starts_with('%')
}

fn is_optional(param: &ParamDef) -> bool {
    param.optional_marker || param.default.is_some()
}

fn is_rw(param: &ParamDef) -> bool {
    param.traits.iter().any(|t| t == "rw")
}

/// Whether `param` is `&f`, `:&f` or `:f(&g)`.
// Cost: O(1).
fn takes_code(param: &ParamDef) -> bool {
    let renamed = param.sub_signature.as_deref().filter(|_| param.named_alias);
    match renamed {
        Some([inner]) => takes_code(inner),
        _ => param.name.starts_with('&'),
    }
}

/// The type `ty` without its smiley, when it has one.
fn without_smiley(ty: &str) -> Option<&str> {
    [":D", ":U", ":_"]
        .iter()
        .find_map(|smiley| ty.strip_suffix(smiley))
}

/// `Str(Int)` as its target and its source (`Any` for `Str()`).
fn coercion(ty: &str) -> Option<(&str, &str)> {
    let (target, source) = ty.strip_suffix(')')?.split_once('(')?;
    Some((target, if source.is_empty() { "Any" } else { source }))
}

/// Whether rakudo's optimizer stops at `param` of an `only` sub and leaves
/// the call to the binder.
// Cost: O(t + c), t = length of the type name, c = `captures`.
fn stops_the_judgement(param: &ParamDef, captures: &[&str]) -> bool {
    takes_many(param)
        || param.is_invocant
        || param.default.is_some()
        || takes_code(param)
        || is_rw(param)
        || param.type_constraint.as_deref().is_some_and(|ty| {
            ty.ends_with(":D")
                || ty.ends_with(":U")
                // The type of an `Int() @a` is its elements'.
                || coercion(ty).is_some() && !param.name.starts_with(['@', '%'])
                || captures.contains(&ty)
        })
}

/// Whether rakudo's optimizer leaves a call that dies with `error` to the
/// binder: a parameter it does not judge stands ahead of the one that
/// refused, or is that one.
// Cost: O(p * t + |message|), p = parameters, t = length of a type name.
pub(in crate::runtime) fn left_to_the_binder(
    error: &str,
    params: &[ParamDef],
    args: &[Value],
) -> bool {
    // The named parameters follow the positional ones, and rakudo gives each
    // of them the argument in its place, too.
    let places = || params.iter().filter(|param| !slurps_named(param));
    let judged = if error.contains("Too few positionals passed")
        || error.contains("Required named parameter '")
    {
        let passed = args
            .iter()
            .filter(|arg| !matches!(arg.view(), ValueView::Pair(..)))
            .count();
        passed + 1
    } else if error.contains("Too many positionals passed") {
        usize::MAX
    } else if let Some((name, _)) = error
        .split_once("parameter '")
        .and_then(|(_, rest)| rest.split_once('\''))
    {
        // An unnamed parameter cannot be told from the message.
        match places().position(|param| param_display_name(param) == name) {
            Some(place) if name != "<anon>" => place + 1,
            _ => return false,
        }
    } else {
        return false;
    };
    places().take(judged).any(|param| stops_the_judgement(param, &[]))
}

impl Interpreter {
    /// Whether `args` can never bind to the parameters of an `only` sub.
    // Cost: O(p * (a + t)), p = parameters, a = arguments, t = one type match.
    pub(super) fn only_refutes(
        &mut self,
        params: &[ParamDef],
        args: &[Value],
        user_types: &UnitTypes<'_>,
    ) -> bool {
        let mut left = args.iter();
        // Rakudo gives each parameter the argument in its place, a named one
        // too: that is room for one positional more.
        let mut named_places = 0;
        let mut captures: Vec<&str> = Vec::new();
        for param in params {
            if slurps_named(param) {
                continue;
            }
            if param.named {
                // As for a positional with a default or a coercion type,
                // rakudo judges neither it nor what follows it
                // (`sub f($n, :$a = 42, :$c!) { }; f(10)`).
                if stops_the_judgement(param, &captures) {
                    return false;
                }
                // `sub f(:$a!) { }`: `f()` is refuted, and `f(1)` is not.
                if param.required && left.len() <= named_places {
                    return true;
                }
                named_places += 1;
                continue;
            }
            if stops_the_judgement(param, &captures) {
                return false;
            }
            captures.extend(param.type_capture.as_deref());
            let Some(arg) = left.next() else {
                if is_optional(param) {
                    continue;
                }
                return true;
            };
            match self.static_fit(param, arg, user_types) {
                // A native parameter unboxes its argument at run time; rakudo
                // judges it only for a lone argument.
                Fit::Never | Fit::Fits if is_native(param) && args.len() > 1 => return false,
                Fit::Never => return true,
                Fit::Unsure => return false,
                Fit::Fits if is_native(param) => return false,
                Fit::Fits => {}
            }
        }
        // Too many positionals. One in the place of a named parameter is left
        // to the binder (`sub f($n, :$a) {}; f(1, 2)`, but not `f(1, 2, 3)`).
        left.len() > named_places
    }

    /// Whether `args` can never bind to any of a multi's `candidates`.
    // Cost: O(c * p * t), c = candidates, p = parameters, t = one type match.
    pub(super) fn multi_refutes(
        &mut self,
        candidates: &[&[ParamDef]],
        args: &[Value],
        user_types: &UnitTypes<'_>,
    ) -> bool {
        let of_arity: Vec<&[ParamDef]> = candidates
            .iter()
            .copied()
            .filter(|params| takes_count(params, args.len()))
            .collect();
        if of_arity.is_empty() {
            return true;
        }
        // Rakudo's walk over the sorted candidates gives up where the first
        // tier ends, once a candidate takes the number of arguments.
        if !self.in_one_tier(candidates, user_types) {
            return false;
        }
        // One `Str()` anywhere leaves every call some candidate has the arity
        // for to the dispatcher.
        let coerces_any = |param: &ParamDef| {
            param
                .type_constraint
                .as_deref()
                .and_then(coercion)
                .is_some_and(|(_, source)| source == "Any")
        };
        if candidates.iter().any(|params| params.iter().any(coerces_any)) {
            return false;
        }
        // Rakudo refutes a family of plain candidates, and one where each has
        // to be tried by binding; a mixture of the two is the dispatcher's.
        let tried = of_arity.iter().filter(|params| params.iter().any(needs_bind_check)).count();
        if tried != 0 && tried != of_arity.len() {
            return false;
        }
        // A literal is no container: a lone one refutes an `is rw` parameter,
        // when each candidate of its arity has one.
        let all_rw =
            args.len() == 1 && of_arity.iter().all(|params| params.iter().any(is_rw));
        of_arity.iter().all(|params| {
            let mut never = false;
            for (param, arg) in params.iter().filter(|p| is_fixed(p)).zip(args) {
                if all_rw && is_rw(param) && !matches!(arg.view(), ValueView::Package(_)) {
                    never = true;
                    continue;
                }
                match self.static_fit(param, arg, user_types) {
                    Fit::Never => never = true,
                    Fit::Unsure => return false,
                    Fit::Fits => {}
                }
            }
            never
        })
    }

    /// Whether no candidate is narrower than another, in the order of their
    /// declarations.
    // Cost: O(c^2 * p * t), c = candidates, p = parameters, t = one type match.
    fn in_one_tier(&self, candidates: &[&[ParamDef]], user_types: &UnitTypes<'_>) -> bool {
        if candidates.len() < 2 {
            return true;
        }
        let shapes: Vec<_> = candidates
            .iter()
            .map(|params| self.declared_shape(&params.iter().collect::<Vec<_>>(), None))
            .collect();
        if self.declared_tiers(&shapes).iter().any(|tier| *tier != 0) {
            return false;
        }
        // The unit's own types are not declared yet.
        let type_at = |params: &[ParamDef], at: usize| {
            params
                .iter()
                .filter(|p| is_fixed(p))
                .nth(at)
                .map(|p| p.type_constraint.clone().unwrap_or_else(|| "Any".to_string()))
        };
        let is_kind_of = |ty: &str, other: &str| {
            user_types.written_type(ty).is_some_and(|(_, parents)| {
                matches!(other, "Any" | "Mu")
                    || parents.iter().any(
                        |parent| matches!(parent.view(), ValueView::Package(name) if name.as_str() == other),
                    )
            })
        };
        !candidates.iter().enumerate().any(|(i, a)| {
            candidates.iter().enumerate().any(|(j, b)| {
                i != j
                    && (0..a.len().min(b.len())).any(|at| {
                        type_at(a, at)
                            .zip(type_at(b, at))
                            .is_some_and(|(a, b)| a != b && is_kind_of(&a, &b))
                    })
            })
        })
    }

    /// Whether the nominal type of `param` takes the static argument `arg`.
    // Cost: O(t), one type match.
    fn static_fit(&mut self, param: &ParamDef, arg: &Value, user_types: &UnitTypes<'_>) -> Fit {
        // A native variable is judged by the type its value is boxed as. A
        // native parameter leaves it to the binder.
        let boxed = match arg.view() {
            ValueView::Package(name) => boxed_native(name.as_str()),
            _ => None,
        };
        let arg = match &boxed {
            Some(_) if is_native(param) => return Fit::Fits,
            Some(boxed) => boxed,
            None => arg,
        };
        let declared = param.type_constraint.as_deref();
        let role;
        let arg = match sigil_argument(arg) {
            Some((name, element)) => {
                if self.sigil_never_fits(param, name, element, user_types) {
                    return Fit::Never;
                }
                role = Value::package(crate::symbol::Symbol::intern(name));
                &role
            }
            None => arg,
        };
        let ty = match (param.name.chars().next(), declared, &param.literal_value) {
            // The type of an `Int @a` is its elements'.
            (Some('@'), ..) => "Positional",
            (Some('%'), ..) => "Associative",
            (Some('&'), ..) => "Callable",
            (_, Some(ty), _) => without_smiley(ty).unwrap_or(ty),
            (_, None, Some(literal)) => {
                let literal = Value::from(literal.clone());
                return self.fit(crate::runtime::value_type_name(&literal), arg);
            }
            (_, None, None) => "Any",
        };
        if let Some((target, source)) = coercion(ty) {
            if !judgeable(target, user_types) || !judgeable(source, user_types) {
                return Fit::Fits;
            }
            return match self.fit(target, arg) {
                Fit::Never => self.fit(source, arg),
                fit => fit,
            };
        }
        if crate::native_types::is_native_type_name(ty) {
            return native_fit(ty, arg);
        }
        if let Some((own, parents)) = user_types.written_type(ty) {
            return self.unit_type_fit(own, parents, user_types.is_role(ty), arg);
        }
        if !judgeable(ty, user_types) {
            return Fit::Fits;
        }
        // A type object of a parametric type is the binder's (`f(Array)`).
        if ty.contains('[') && matches!(arg.view(), ValueView::Package(_)) {
            return Fit::Unsure;
        }
        self.fit(ty, arg)
    }

    /// Whether the element type of an argument with a sigil, whose type is
    /// `role` of `element`, refuses the parameter: `my Int @v` for `Str @x`.
    /// An element type that a parameter's may be a kind of is the binder's, as
    /// are native ones and those the unit declares.
    // Cost: O(t), two type matches.
    fn sigil_never_fits(
        &mut self,
        param: &ParamDef,
        role: &str,
        element: Option<&str>,
        user_types: &UnitTypes<'_>,
    ) -> bool {
        let element_of = |ty: &str| {
            let ty = without_smiley(ty).unwrap_or(ty);
            (judgeable(ty, user_types)
                && !ty.contains(['[', '(', '{', ','])
                && !crate::native_types::is_native_type_name(ty))
            .then(|| ty.to_string())
        };
        // `Int @a`, or `Array[Int] $a`.
        let wanted = match (param.name.chars().next(), param.type_constraint.as_deref()) {
            (Some('@'), Some(ty)) if role == "Positional" => ty,
            (Some('%'), Some(ty)) if role == "Associative" => ty,
            (Some('@' | '%' | '&'), _) | (_, None) => return false,
            (_, Some(ty)) => match ty.strip_suffix(']').and_then(|ty| ty.split_once('[')) {
                Some((outer, inner)) if matches!(
                    (outer, role),
                    ("Positional" | "Array", "Positional") | ("Associative" | "Hash", "Associative")
                ) => inner,
                _ => return false,
            },
        };
        let (Some(wanted), Some(given)) = (element_of(wanted), element.and_then(element_of)) else {
            return false;
        };
        let given = Value::package(crate::symbol::Symbol::intern(&given));
        self.fit(&wanted, &given) == Fit::Never
    }

    /// Whether the unit's own type `ty`, a kind of `parents`, takes the static
    /// argument `arg`. The value of a type that `ty` is a kind of may be a `ty`.
    // Cost: O(p) type matches, p = parents.
    fn unit_type_fit(&mut self, ty: &str, parents: &[Value], is_role: bool, arg: &Value) -> Fit {
        let given = match arg.view() {
            ValueView::Package(name) if name.as_str() == ty => return Fit::Fits,
            ValueView::Package(name) => name.as_str().to_string(),
            _ => crate::runtime::value_type_name(arg).to_string(),
        };
        // What the variable holds may have the role mixed in.
        if is_role && sigil_argument(arg).is_some() {
            return Fit::Unsure;
        }
        let may_stand_for = matches!(given.as_str(), "Any" | "Mu" | "Junction")
            || parents.iter().any(|parent| self.type_matches_value(&given, parent));
        if may_stand_for { Fit::Unsure } else { Fit::Never }
    }

    /// Whether the type `ty` takes the static argument `arg`.
    // Cost: O(t), one type match.
    fn fit(&mut self, ty: &str, arg: &Value) -> Fit {
        if self.type_matches_value(ty, arg) {
            return Fit::Fits;
        }
        if let ValueView::Package(name) = arg.view() {
            // `Junction` is no `Any`, yet a junction binds one value at a
            // time: the binder decides (`f(Junction)`).
            if name.as_str() == "Junction" {
                return Fit::Unsure;
            }
            // What a variable with a sigil holds may be more than its role
            // tells: an Array is a `Cool` and an `Iterable`.
            if let Some((role, _)) = sigil_argument(arg)
                && sigil_values(role)
                    .iter()
                    .any(|held| self.type_matches_value(ty, &core_type(held)))
            {
                return Fit::Unsure;
            }
            let param_type = Value::package(crate::symbol::Symbol::intern(ty));
            if self.type_matches_value(name.as_str(), &param_type) {
                return Fit::Unsure;
            }
        }
        Fit::Never
    }
}

/// Core types a variable of the sigil's `role` may hold that say what else its
/// value can be. Rakudo refuses `f(@v)` for an `Iterable` or a `Seq` parameter,
/// though the call may bind.
// Cost: O(1).
fn sigil_values(role: &str) -> &'static [&'static str] {
    match role {
        "Positional" => &["Array", "Seq"],
        "Associative" => &["Hash"],
        _ => &["Sub", "Block"],
    }
}

fn core_type(name: &str) -> Value {
    Value::package(crate::symbol::Symbol::intern(name))
}

/// Whether `param` is one a call has to bind to see if it accepts: a `where`,
/// a literal, a sub-signature, a named or a slurpy one (`*%h` refuses nothing).
fn needs_bind_check(param: &ParamDef) -> bool {
    param.where_constraint.is_some()
        || param.literal_value.is_some()
        || param.sub_signature.is_some()
        || ((param.named || takes_many(param)) && !slurps_named(param))
}

/// The type object of what a value of the native type `ty` is boxed as.
// Cost: O(t), t = length of the name.
fn boxed_native(ty: &str) -> Option<Value> {
    let boxed = match crate::native_types::native_family(ty)? {
        "num" => "Num",
        "str" => "Str",
        _ => "Int",
    };
    Some(Value::package(crate::symbol::Symbol::intern(boxed)))
}

fn is_native(param: &ParamDef) -> bool {
    param
        .type_constraint
        .as_deref()
        .is_some_and(crate::native_types::is_native_type_name)
}

fn is_fixed(param: &ParamDef) -> bool {
    !param.named && !takes_many(param)
}

/// Whether a multi candidate with `params` has the arity for `count`
/// positionals.
// Cost: O(p), p = parameters.
fn takes_count(params: &[ParamDef], count: usize) -> bool {
    let fixed = params.iter().filter(|p| is_fixed(p));
    let required = fixed.clone().filter(|p| !is_optional(p)).count();
    let many = params
        .iter()
        .any(|p| !p.named && takes_many(p) && !slurps_named(p));
    count >= required && (many || count <= fixed.count())
}

/// Whether `ty` is a core type the pass can judge an argument by: no type the
/// unit declares itself, whose values only the binder knows.
// Cost: O(t), t = length of the type name.
fn judgeable(ty: &str, user_types: &UnitTypes<'_>) -> bool {
    let base = ty.split('[').next().unwrap_or(ty);
    !ty.contains(['(', '{'])
        && !user_types.declared.contains(base)
        && crate::known_types::is_known_type_constraint(base)
}

/// Whether the native type `ty` takes `arg`: rakudo refutes an `Int`, `Num` or
/// `Str` literal of another kind and leaves the rest to the binder.
// Cost: O(t), t = length of the type name.
fn native_fit(ty: &str, arg: &Value) -> Fit {
    let given = match arg.view() {
        ValueView::Int(_) => "int",
        ValueView::Str(_) => "str",
        ValueView::Num(_) => "num",
        _ => return Fit::Fits,
    };
    let wanted = match ty {
        "str" => "str",
        _ if ty.starts_with("num") => "num",
        _ if ty.starts_with(['i', 'u']) || ty == "byte" => "int",
        _ => return Fit::Fits,
    };
    if given == wanted {
        Fit::Fits
    } else {
        Fit::Never
    }
}
