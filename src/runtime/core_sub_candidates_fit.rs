//! Whether some candidate of a built-in function takes the arguments of a
//! call (#24441): `keys($a, $b)`, `reduce($a, $b)`, `trim((a => 1))`.
//!
//! mutsu implements its built-in routines in Rust, and most of them read
//! whatever they are given. What Rakudo's candidates take is in
//! `rakudo_candidates.txt`; this module reads a routine's rows once and judges
//! a call by them before the routine runs, as Rakudo's dispatch does.

use super::*;
use crate::builtins::rakudo_candidates::core_sub_signatures;
use crate::builtins::rakudo_core_sub_names::CORE_SUB_NAMES;
use crate::builtins::rakudo_protos::{ProtoArity, proto_arity};
use std::sync::OnceLock;

/// The kinds of a defined value that a parameter's type settles at once.
mod kind {
    pub(super) const INT: u16 = 1 << 0;
    pub(super) const BOOL: u16 = 1 << 1;
    pub(super) const NUM: u16 = 1 << 2;
    pub(super) const RAT: u16 = 1 << 3;
    pub(super) const COMPLEX: u16 = 1 << 4;
    pub(super) const STR: u16 = 1 << 5;
    pub(super) const LIST: u16 = 1 << 6;
    pub(super) const HASH: u16 = 1 << 7;
    pub(super) const CODE: u16 = 1 << 8;
    /// Any other value: only its type can tell.
    pub(super) const OTHER: u16 = 1 << 9;

    pub(super) const REAL: u16 = INT | BOOL | NUM | RAT;
    pub(super) const COOL: u16 = REAL | COMPLEX | STR | LIST | HASH;
    pub(super) const DEFINED: u16 = COOL | CODE;
    pub(super) const ALL: u16 = DEFINED | OTHER;
}

/// What one positional parameter takes.
struct Wanted {
    /// The kinds it surely takes.
    kinds: u16,
    /// Its type, without a smiley; what it accepts, for a coercion.
    type_name: &'static str,
    /// Whether it wants a defined value (`:D`) or a type object (`:U`).
    defined: Option<bool>,
    /// The coercion method of `Int(Any)` or `Numeric(Any)`.
    coercion: Option<&'static str>,
}

/// The positional parameters of one candidate.
struct Shape {
    wanted: Vec<Wanted>,
    required: usize,
    /// Whether a slurpy or a capture takes the rest.
    rest: bool,
}

/// What a call of one routine is judged by.
struct Plan {
    arity: ProtoArity,
    shapes: Vec<Shape>,
    /// Whether a string among the arguments has to spell a number.
    reads_numbers: bool,
}

/// Whether the routine `name` reads each argument as a number.
// Cost: O(1).
fn reads_numbers(name: &str) -> bool {
    matches!(
        name,
        "log" | "atan2" | "roots" | "round" | "is-prime" | "sin" | "cos" | "tan" | "sec" | "cosec"
            | "cotan" | "asin" | "acos" | "atan" | "asec" | "acosec" | "acotan" | "sinh" | "cosh"
            | "tanh" | "sech" | "cosech" | "cotanh" | "asinh" | "acosh" | "atanh" | "asech"
            | "acosech" | "acotanh"
    )
}

/// Whether the function `name` counts to its argument when that is no list:
/// `combinations(2.5)` is `combinations(2)`.
// Cost: O(1).
fn counts_to_argument(name: Symbol) -> bool {
    crate::sym_in!(name, "combinations" | "permutations")
}

/// The kind of `value`, which is no container.
// Cost: O(1).
fn kind_of(value: &Value) -> u16 {
    match value.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => kind::INT,
        ValueView::Bool(_) => kind::BOOL,
        ValueView::Num(_) => kind::NUM,
        ValueView::Rat(..) => kind::RAT,
        ValueView::Complex(..) => kind::COMPLEX,
        ValueView::Str(_) => kind::STR,
        ValueView::Array(..) => kind::LIST,
        ValueView::Hash(_) => kind::HASH,
        ValueView::Sub(_) | ValueView::WeakSub(_) | ValueView::Routine { .. } => kind::CODE,
        _ => kind::OTHER,
    }
}

/// The kinds a defined-or-not parameter of type `name` surely takes.
// Cost: O(1).
fn kinds_of_type(name: &str) -> u16 {
    match name {
        "Mu" | "Any" => kind::ALL,
        "Cool" => kind::COOL,
        "Numeric" => kind::REAL | kind::COMPLEX,
        "Real" => kind::REAL,
        "Int" => kind::INT | kind::BOOL,
        "Bool" => kind::BOOL,
        "Num" => kind::NUM,
        "Complex" => kind::COMPLEX,
        "Str" => kind::STR,
        "Positional" => kind::LIST,
        "Iterable" => kind::LIST | kind::HASH,
        "Associative" => kind::HASH,
        "Callable" => kind::CODE,
        _ => 0,
    }
}

/// The boxed type a native parameter type takes, or the type itself.
// Cost: O(1).
fn boxed(name: &'static str) -> &'static str {
    match name {
        "int" | "uint" | "atomicint" => "Int",
        "num" => "Num",
        "str" => "Str",
        _ if name == "array" || name.starts_with("array::") => "Positional",
        _ => name,
    }
}

/// `list` split at the commas outside brackets.
// Cost: O(|list|).
fn split_parameters(list: &'static str) -> Vec<&'static str> {
    let mut depth = 0i32;
    let mut from = 0;
    let mut parts = Vec::new();
    for (at, c) in list.char_indices() {
        match c {
            '(' | '[' | '{' | '<' => depth += 1,
            ')' | ']' | '}' | '>' => depth -= 1,
            ',' if depth == 0 => {
                parts.push(list[from..at].trim());
                from = at + 1;
            }
            _ => {}
        }
    }
    parts.push(list[from..].trim());
    parts.retain(|part| !part.is_empty());
    parts
}

/// The type and the variable of the parameter `text`; the type is empty when
/// none is written.
// Cost: O(|text|).
fn type_and_variable(text: &'static str) -> (&'static str, &'static str) {
    if text.starts_with(['$', '@', '%', '&', '\\', '*', '+', '|', ':']) {
        return ("", text);
    }
    text.split_once(' ').unwrap_or((text, ""))
}

/// The positional parameters of `signature` (`:(Cool:D $s --> Str:D)`).
// Cost: O(|signature|).
fn shape(signature: &'static str) -> Option<Shape> {
    let list = signature.strip_prefix(":(")?.strip_suffix(')')?;
    let list = list.split(" --> ").next()?;
    let mut shape = Shape {
        wanted: Vec::new(),
        required: 0,
        rest: false,
    };
    for text in split_parameters(list) {
        let (declared, variable) = type_and_variable(text);
        // A named parameter, or the slurpy of the named arguments.
        if variable.starts_with(':') || variable.starts_with("*%") {
            continue;
        }
        if variable.starts_with(['|', '*', '+']) {
            shape.rest = true;
            break;
        }
        let (accepted, coercion) = match declared.split_once('(') {
            Some((target, from)) => (
                from.trim_end_matches(')'),
                ["Int", "Numeric"].into_iter().find(|name| *name == target),
            ),
            None => (declared, None),
        };
        let (type_name, defined) = match accepted.rsplit_once(':') {
            Some((name, "D")) => (name, Some(true)),
            Some((name, "U")) => (name, Some(false)),
            Some((name, "_")) => (name, None),
            _ => (accepted, None),
        };
        let type_name = match (type_name, variable.chars().next()) {
            ("", Some('@')) => "Positional",
            ("", Some('%')) => "Associative",
            ("", Some('&')) => "Callable",
            ("", _) => "Any",
            (name, _) => boxed(name),
        };
        let kinds = match defined {
            None => kinds_of_type(type_name),
            Some(true) => kinds_of_type(type_name) & kind::DEFINED,
            Some(false) => 0,
        };
        if !variable.contains(" = ") && !variable.ends_with('?') {
            shape.required = shape.wanted.len() + 1;
        }
        shape.wanted.push(Wanted {
            kinds,
            type_name,
            defined,
            coercion,
        });
    }
    Some(shape)
}

/// The plan of the core multi `name`; `None` for a routine that is no multi,
/// or one whose arguments mutsu passes in a form of its own.
// Cost: O(n log b + s), n = |name|, b = bytes of the table, s = length of the
// routine's signatures.
fn plan(name: &str) -> Option<Plan> {
    if name.contains(':') || matches!(name, "return" | "substr-rw" | "EVAL" | "EVALFILE") {
        return None;
    }
    let arity = proto_arity(name)?;
    let shapes: Option<Vec<Shape>> = core_sub_signatures(name).map(shape).collect();
    Some(Plan {
        arity,
        reads_numbers: reads_numbers(name),
        shapes: shapes.filter(|shapes| !shapes.is_empty())?,
    })
}

/// The plan of the core multi `name`, made on its first call.
// Cost: O(1) after that.
fn plan_of(name: Symbol) -> Option<&'static Plan> {
    static INDEX: crate::symbol::SymbolMemo = crate::symbol::SymbolMemo::new();
    static PLANS: OnceLock<Box<[OnceLock<Option<Plan>>]>> = OnceLock::new();
    let index = INDEX.get(name, |name| {
        CORE_SUB_NAMES
            .binary_search(name)
            .map_or(0, |at| at as u16 + 1)
    });
    let at = usize::from(index.checked_sub(1)?);
    let plans =
        PLANS.get_or_init(|| (0..CORE_SUB_NAMES.len()).map(|_| OnceLock::new()).collect());
    plans[at].get_or_init(|| plan(name.as_str())).as_ref()
}

/// Whether `arg` is a named argument.
// Cost: O(1).
fn is_named(arg: &Value) -> bool {
    matches!(arg.view(), ValueView::Pair(..))
}

/// The value in `arg`'s containers.
// Cost: O(1).
fn bare(arg: &Value) -> Value {
    arg.deref_container().descalarize().clone()
}

impl Shape {
    // Cost: O(1).
    fn takes_count(&self, given: usize) -> bool {
        given >= self.required && (self.rest || given <= self.wanted.len())
    }
}

/// Whether the kinds of the arguments alone show that a candidate of the
/// built-in function `name` takes them, or `name` has no candidates to judge
/// by.
// Cost: O(a * c), a = arguments, c = candidates.
#[inline]
pub(crate) fn surely_taken(name: Symbol, args: &[Value]) -> bool {
    let Some(plan) = plan_of(name) else {
        return true;
    };
    let counted = args.len() == 1 && counts_to_argument(name);
    !(counted && !matches!(args[0].view(), ValueView::Int(_))) && kinds_fit(plan, args)
}

// Cost: O(a * c), a = arguments, c = candidates.
fn kinds_fit(plan: &Plan, args: &[Value]) -> bool {
    let given = args.iter().filter(|arg| !is_named(arg)).count();
    plan.arity.takes(given)
        && plan.shapes.iter().any(|shape| {
            shape.takes_count(given)
                && args
                    .iter()
                    .filter(|arg| !is_named(arg))
                    .zip(&shape.wanted)
                    .all(|(arg, wanted)| {
                        let kind = kind_of(arg);
                        if plan.reads_numbers && kind == kind::STR {
                            return false;
                        }
                        wanted.kinds == kind::ALL && wanted.coercion.is_none()
                            || kind & wanted.kinds & !kind::OTHER != 0
                                && wanted.coercion.is_none_or(|to| {
                                    kind & kinds_of_type(to) != 0
                                })
                    })
        })
}

/// The error of coercing `value` for the routine `name`, given that of the
/// method `target`. Only the parameters of `round` are coerced by the binder,
/// which says that a value without such a method has no coercion.
// Cost: O(1), or O(m) for `round`, m = length of the message.
fn coercion_error(name: Symbol, error: RuntimeError, target: &str, value: &Value) -> RuntimeError {
    let absent = [
        format!("Cannot resolve caller {target}("),
        format!("No such method '{target}' for"),
    ];
    if name == crate::sym!("round")
        && absent.iter().any(|start| error.message.starts_with(start.as_str()))
    {
        return crate::runtime::types::coerce_impossible_error(target, value);
    }
    error
}

impl Interpreter {
    /// `args` as a candidate of the built-in function `name` binds them, a
    /// value given for an `Int(Any)` or a `Numeric(Any)` coerced; `None` when
    /// they can stay. It is an error when no candidate takes them.
    // Cost: O(a * c) type checks, a = arguments, c = candidates; plus the
    // coercions.
    pub(crate) fn bind_core_candidate(
        &mut self,
        name: Symbol,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let Some(plan) = plan_of(name) else {
            return Ok(None);
        };
        if let [count] = args
            && counts_to_argument(name)
            && !matches!(count.view(), ValueView::Int(_))
        {
            return self.count_to_argument(count);
        }
        if kinds_fit(plan, args) {
            return Ok(None);
        }
        let places: Vec<usize> = (0..args.len()).filter(|&at| !is_named(&args[at])).collect();
        let values: Vec<Value> = places.iter().map(|&at| bare(&args[at])).collect();
        // A Junction runs the routine for each of its values.
        if values
            .iter()
            .any(|value| matches!(value.view(), ValueView::Junction { .. } | ValueView::Proxy { .. }))
        {
            return Ok(None);
        }
        if !plan.arity.takes(values.len()) {
            return Err(RuntimeError::new(plan.arity.mismatch_message(values.len())));
        }
        // Of the candidates that take them, the one that coerces the fewest: an
        // `Iterable` parameter is narrower than `Int(Any)`.
        let mut fitting: Option<(usize, &Shape)> = None;
        for shape in &plan.shapes {
            if !shape.takes_count(values.len()) {
                continue;
            }
            let mut pairs = values.iter().zip(&shape.wanted);
            if !pairs.all(|(value, wanted)| self.fits(value, wanted)) {
                continue;
            }
            let coerced = values
                .iter()
                .zip(&shape.wanted)
                .filter(|(value, wanted)| {
                    wanted
                        .coercion
                        .is_some_and(|target| !self.type_matches_value(target, value))
                })
                .count();
            if fitting.is_none_or(|(fewest, _)| coerced < fewest) {
                fitting = Some((coerced, shape));
            }
        }
        let Some((_, shape)) = fitting else {
            return Err(Self::core_sub_no_match(name.as_str(), args));
        };
        if plan.reads_numbers {
            values.iter().try_for_each(crate::runtime::utils::check_str_numeric)?;
        }
        let mut bound: Option<Vec<Value>> = None;
        for ((value, wanted), &at) in values.iter().zip(&shape.wanted).zip(&places) {
            let Some(target) = wanted.coercion else {
                continue;
            };
            if !self.type_matches_value(target, value) {
                let read = self
                    .call_reader(value, target)
                    .map_err(|error| coercion_error(name, error, target, value))?;
                Self::unhandled_failure_error(&read)?;
                bound.get_or_insert_with(|| args.to_vec())[at] = read;
            }
        }
        Ok(bound)
    }

    /// The one argument of `combinations` or `permutations`, read as an `Int`
    /// unless it is a list.
    // Cost: O(1), or that of the coercion.
    fn count_to_argument(&mut self, count: &Value) -> Result<Option<Vec<Value>>, RuntimeError> {
        let value = bare(count);
        let number = match value.view() {
            ValueView::Bool(truth) => Value::int(i64::from(truth)),
            _ if self.type_matches_value("Iterable", &value)
                || matches!(value.view(), ValueView::Junction { .. } | ValueView::Proxy { .. }) =>
            {
                return Ok(None);
            }
            _ => {
                let read = self.call_reader(&value, "Int")?;
                Self::unhandled_failure_error(&read)?;
                read
            }
        };
        Ok(Some(vec![number]))
    }

    /// Whether the parameter `wanted` takes `value`, which is no container.
    // Cost: O(1) or a type check.
    fn fits(&mut self, value: &Value, wanted: &Wanted) -> bool {
        if kind_of(value) & wanted.kinds != 0 {
            return true;
        }
        let undefined = matches!(
            value.view(),
            ValueView::Package(_) | ValueView::ParametricRole { .. } | ValueView::Nil
        );
        if wanted.defined.is_some_and(|defined| defined == undefined) {
            return false;
        }
        // An `@` parameter reads a `Seq` through its cache.
        if wanted.type_name == "Positional"
            && matches!(value.view(), ValueView::Seq(_) | ValueView::LazyList(_))
        {
            return true;
        }
        wanted.type_name == "Any" || self.type_matches_value(wanted.type_name, value)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn plans_follow_the_candidates() {
        let taken = |name: &str, args: &[Value]| surely_taken(Symbol::intern(name), args);
        let (int, text) = (Value::int(5), Value::str("a".to_string()));
        assert!(taken("keys", std::slice::from_ref(&int)));
        assert!(!taken("keys", &[int.clone(), int.clone()]));
        assert!(taken("abs", std::slice::from_ref(&int)));
        assert!(taken("index", &[text.clone(), text.clone()]));
        assert!(!taken("exp", &[int.clone(), text.clone()]));
        assert!(!taken("reduce", &[int.clone(), int.clone()]));
        assert!(taken("chop", &[text.clone(), int.clone()]));
        assert!(!taken("chop", &[text.clone(), text.clone()]), "coerced");
        assert!(taken("no-such-routine", &[text]));
    }

    #[test]
    fn every_multi_has_a_plan() {
        for name in CORE_SUB_NAMES.iter() {
            for signature in core_sub_signatures(name) {
                assert!(shape(signature).is_some(), "{name} {signature}");
            }
        }
    }
}
