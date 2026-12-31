//! `Cool`'s string routines (`lc $x`, `substr($x, 0, 2)`, ...) are defined in
//! rakudo as `sub lc(\x) { x.lc }`: the routine form is the method form. A
//! class that declares (or composes a role that declares) its own `lc` is
//! therefore reached through `lc($obj)` too -- Red's `Column` answers
//! `lc .email` with a `Lowercase` AST node, not a lowercased `Str`.
//!
//! The native routine arms stringify their argument, so without this the
//! routine form silently bypassed the object's own method.

use crate::runtime::Interpreter;
use crate::runtime::str_subclass_stringy::{str_mixin_payload, str_subclass_payload};
use crate::value::{RuntimeError, Value, ValueView};

/// The `Cool` string routines that rakudo defines as `x.NAME(|rest)`.
const METHOD_FORWARDING_ROUTINES: &[&str] = &[
    "lc",
    "uc",
    "fc",
    "tc",
    "tclc",
    "wordcase",
    "flip",
    "trim",
    "trim-leading",
    "trim-trailing",
    "chomp",
    "chop",
    "ord",
    "ords",
    "lines",
    "words",
    "substr",
    "substr-rw",
    "samecase",
    "samemark",
    "samespace",
];

/// Cool routines outside [`METHOD_FORWARDING_ROUTINES`] whose routine form is
/// also `x.NAME` in rakudo, so an unhandled `Failure` argument is thrown.
const FAILURE_THROWING_ROUTINES: &[&str] = &[
    "chars", "chr", "sqrt", "abs", "floor", "ceiling", "round", "truncate", "sign", "exp",
    "log", "log2", "log10", "sin", "cos", "tan", "asin", "acos", "atan", "sinh", "cosh", "tanh",
    "cis", "polymod", "expmod", "is-prime", "lsb", "msb",
];

/// Whether the native arm of the routine `name` reads some argument in `args`
/// as text or as a number that only the method can judge: a `Whatever`, a
/// regex, a code object, a pair or a set is no `Cool`, and a list has a number of its
/// own.
// Cost: O(a), a = arguments, plus O(n), n = the elements of a list, up to the
// first object.
fn method_judges(name: &str, args: &[Value]) -> bool {
    let bare = |arg: &Value| arg.deref_container().descalarize().clone();
    let no_cool = |value: &Value| {
        matches!(
            value.view(),
            ValueView::Whatever
                | ValueView::Regex(_)
                | ValueView::RegexWithAdverbs(..)
                | ValueView::ValuePair(..)
                | ValueView::Sub(_)
                | ValueView::Routine { .. }
                | ValueView::Set(..)
                | ValueView::Bag(..)
                | ValueView::Mix(..)
        ) || matches!(value.view(), ValueView::Instance { class_name, .. }
            if matches!(class_name.as_str(), "Date" | "DateTime"))
    };
    let undefined =
        |value: &Value| matches!(value.view(), ValueView::Package(_) | ValueView::Nil);
    let Some(first) = args.first().map(bare) else {
        return false;
    };
    // `uc(@a)` asks the elements of `@a` for their `Str`.
    if (METHOD_FORWARDING_ROUTINES.contains(&name) || matches!(name, "chars" | "index" | "rindex" | "indices" | "uniname"))
        && Interpreter::list_str_needs_interpreter(&first)
    {
        return true;
    }
    match name {
        "lc" | "uc" | "fc" | "tc" | "tclc" | "wordcase" | "flip" | "chars" | "chomp" | "chop"
        | "ord" | "ords" | "chr" | "uniname" | "uninames" | "unival" | "univals" | "uniprop"
        | "uniprops" | "unimatch" | "uniparse" | "lines" | "words" | "index" | "rindex" | "indices" | "substr" => no_cool(&first),
        "samecase" | "samemark" => {
            let unfit = |value: &Value| no_cool(value) || undefined(value);
            unfit(&first) || args.get(1).is_some_and(|arg| unfit(&bare(arg)))
        }
        "floor" | "ceiling" => {
            matches!(first.view(), ValueView::Bool(_) | ValueView::Complex(..))
        }
        "is-prime" => first.is_range() || matches!(first.view(), ValueView::Array(..) | ValueView::Hash(_)),
        "round" => {
            matches!(first.view(), ValueView::Bool(_) | ValueView::Complex(..))
                || args.len() == 2
                    && !no_cool(&first)
                && args.iter().map(bare).any(|arg| {
                    !matches!(
                        arg.view(),
                        ValueView::Int(_)
                            | ValueView::BigInt(_)
                            | ValueView::Num(_)
                            | ValueView::Rat(..)
                            | ValueView::Package(_)
                            | ValueView::Nil
                    )
                })
        }
        "roots" => args.get(1).is_some_and(|arg| undefined(&bare(arg))),
        "permutations" => first.is_range(),
        "split" => {
            args.len() > 1
                && (undefined(&first)
                    || Interpreter::list_str_needs_interpreter(&args[1])
                    || matches!(first.view(), ValueView::Whatever | ValueView::Sub(_) | ValueView::Routine { .. }))
        }
        // The method lists a value that is no list first.
        "duckmap" | "deepmap" => args.len() == 2 && bare(&args[1]).is_scalar_leaf(),
        _ => false,
    }
}

/// Whether the routine `name` answers what the method of `invocant` does, where
/// the native arm would answer for the object itself.
///
/// A routine of [`METHOD_FORWARDING_ROUTINES`] reads its invocant as text, which
/// only the method of an object can give, or refuse. The others are the method
/// where the object has its own.
// Cost: O(a), a = arguments, plus one memoized method probe.
fn is_the_method(
    interp: &mut Interpreter,
    name: &str,
    invocant: &Value,
    args: &[Value],
) -> bool {
    // Every call of a core routine asks: a tag probe leaves the plain values.
    if !invocant.is_instance_value() && !invocant.is_mixin_value() {
        return false;
    }
    let reads_text = METHOD_FORWARDING_ROUTINES.contains(&name)
        || matches!(
            name,
            "chars" | "chr" | "uniname" | "uninames" | "unival" | "univals" | "uniprop"
        );
    // `elems($h)` and `sum($h)` of an `is Hash` object count and add its pairs.
    if matches!(name, "elems" | "end" | "sum")
        && args.len() == 1
        && matches!(invocant.view(), ValueView::Instance { attributes, .. }
            if attributes.contains_key(crate::symbol::wk::hash_storage()))
    {
        return true;
    }
    let is_other = match name {
        "defined" | "item" | "elems" | "end" | "sum" => args.len() == 1,
        "split" => true,
        // `reverse(@a)` and `sort(@a)` list anything that is no `Positional`.
        "reverse" | "sort" => {
            args.len() == 1
                && invocant.is_iterable_instance()
                && interp.type_matches_value("Positional", invocant)
        }
        _ => false,
    };
    if !reads_text && !is_other {
        return false;
    }
    // `chars` has a candidate for a `Str`, whatever its class.
    if name == "chars"
        && (str_subclass_payload(invocant).is_some() || str_mixin_payload(invocant).is_some())
    {
        return false;
    }
    match invocant.view() {
        ValueView::Instance { class_name, .. } => {
            reads_text
                && interp
                    .types
                    .user_declared_classes
                    .contains(class_name.as_str())
                || interp.has_user_method_including_role(class_name.as_str(), name)
                // `sum($x)` is `$x.sum`, the sum of `$x.list`.
                || name == "sum" && interp.has_user_method(class_name.as_str(), "list")
        }
        ValueView::Mixin(..) => interp.types.mixin_role_has_method(invocant, name),
        _ => false,
    }
}

impl Interpreter {
    /// `NAME($x, ...)` as `$x.NAME(...)`, which is what the setting's routine
    /// does, where the native arm would read an argument it cannot judge;
    /// `None` for every other call.
    // Cost: O(a), a = arguments, or that of the method.
    pub(super) fn routine_by_its_method(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // `roots($x, $n)` asks `$x` for its number, `expmod` each argument.
        let number = match name {
            "roots" | "roll" => Some((1, "Numeric")),
            "expmod" => Some((args.len(), "Int")),
            _ => None,
        };
        if let Some((count, coercion)) = number {
            for arg in args.iter().take(count) {
                if let Err(err) = self.require_instance_number(&arg.deref_container(), coercion) {
                    return Some(Err(err));
                }
            }
        }
        // `duckmap(&op, $x)` and `split($needle, $x)` name the invocant last.
        let at = usize::from(matches!(name, "duckmap" | "deepmap" | "split"));
        let own = args.get(at).is_some_and(|invocant| {
            let invocant = invocant.deref_container();
            let invocant = invocant.descalarize();
            is_the_method(self, name, invocant, args)
        });
        if !own && !method_judges(name, args) {
            return None;
        }
        let mut rest = args.to_vec();
        let target = rest.remove(at).deref_container().descalarize().clone();
        Some(self.call_method_with_values(target, name, rest))
    }

    /// A numeric routine works on values: what `abs(f())` gets for the `$x`
    /// that `f` answers is the variable's container (#24116). A routine that
    /// folds the elements of its lists reads copies of them while other
    /// threads, which may restructure the lists, run (ADR-0068).
    // Cost: O(a), a = arguments; with other threads O(e), e = elements of the
    // lists, which such a routine walks anyway.
    pub(crate) fn read_cool_routine_args(name: &str, args: &mut [Value]) {
        if crate::value::container_lock::multi_mutator_threads_live()
            && matches!(
                name,
                "any" | "all" | "one" | "none" | "sum" | "min" | "max" | "minmax" | "join"
            )
        {
            for arg in args.iter_mut() {
                let list = std::mem::replace(arg, Value::NIL);
                *arg = match name {
                    // Reads the nested lists too.
                    "join" => {
                        crate::value::container_tree::rendered_copy(&list, false).unwrap_or(list)
                    }
                    _ => crate::value::container_read::read_operand(list),
                };
            }
        }
        if args.iter().any(Value::is_container_ref) && FAILURE_THROWING_ROUTINES.contains(&name) {
            for arg in args {
                *arg = std::mem::replace(arg, Value::NIL).into_deref();
            }
        }
    }

    /// `NAME($obj, ...)` for a user object with its own `NAME` method: the
    /// method answers, as `$obj.NAME(...)`. `None` leaves the routine to the
    /// native arms (every other receiver, every other routine).
    // Cost: O(1) for a name outside the list or a non-object first argument;
    // otherwise one memoized method probe, then the method call itself.
    pub(crate) fn forward_cool_routine_to_method(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        // Cost: O(len(name)) -- one hash probe; every builtin call asks.
        static ROUTINES: std::sync::OnceLock<rustc_hash::FxHashSet<&'static str>> =
            std::sync::OnceLock::new();
        let forwards = ROUTINES
            .get_or_init(|| METHOD_FORWARDING_ROUTINES.iter().copied().collect())
            .contains(name);
        if !forwards && !FAILURE_THROWING_ROUTINES.contains(&name) {
            return None;
        }
        let first = args.first()?;
        // `lc(Failure)` is `Failure.lc`: an unhandled Failure explodes with its
        // exception instead of the routine stringifying its message.
        if let Some(err) = self.failure_to_runtime_error_if_unhandled(first) {
            return Some(Err(err));
        }
        if !forwards {
            return None;
        }
        let class = match first.view() {
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => return None,
        };
        if !self.has_user_method_including_role(&class, name) {
            return None;
        }
        Some(self.call_method_with_values(first.clone(), name, args[1..].to_vec()))
    }
}
