//! A type object given to a built-in that reads a count, a number or a text
//! (#24674): `my Int $n; @a.head($n)`.
//!
//! Rakudo has no rule of its own for this. The built-in reads the argument with
//! `.Numeric`, `.Int`, `Int(...)` or `.Str`, and the type answers: most warn
//! about the undefined value and stand for `0` or `""`, a number type is
//! refused by `Real.Bridge` or by the coercion, and an argument no candidate
//! takes ends the call. [`reading`] says which of them each argument gets;
//! measured against rakudo 2026.11.

use super::Interpreter;
use super::undefined_numeric::routine_no_match;
use crate::runtime::methods_signature_errors::{builtin_method_no_match, builtin_type_declares};
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// What a built-in does with a type object as one of its arguments.
#[derive(Clone, Copy, PartialEq, Debug)]
enum Reading {
    /// Compares it as a number, after which it calls these methods of it. A
    /// type of real numbers is refused by the comparison.
    Number(&'static [&'static str]),
    /// Binds it to an `Int()` parameter, and hands a type object of `Int` on
    /// to what refuses it so.
    Integer(OfInt),
    /// Calls its `Int`.
    IntMethod,
    /// Binds it to a `Str()` parameter, whose value is a native string.
    Text,
    /// Unboxes it as a native string.
    NativeText,
    /// Has no candidate for it.
    Refused,
}

/// How a routine with an `Int()` parameter refuses a type object of `Int`.
#[derive(Clone, Copy, PartialEq, Debug)]
enum OfInt {
    /// As an operand of a comparison.
    Operand,
    /// As a native `int`.
    Native,
    /// As the `Int:D` of the iterator's `skip-at-least`.
    Skipped,
    /// Not at all: it is none.
    Zero,
}

/// Which type objects a parameter leaves out before the argument is read.
#[derive(Clone, Copy, PartialEq)]
enum Leaves {
    /// `Mu` and what else is no `Any`.
    Mu,
    /// All that are no `Cool`: no candidate takes them.
    Uncool,
    /// All that are no `Cool`: the parameter of this name and type refuses.
    Parameter(&'static str, &'static str),
}

/// Whether the call is the function form (`head($n, @list)`), which hands its
/// list on as a `Seq`.
#[derive(Clone, Copy, PartialEq)]
pub(super) enum Form {
    Method,
    Function,
}

/// The invocants that read an argument each in their way.
#[derive(Clone, Copy, PartialEq)]
enum Invocant {
    /// A `List`.
    List,
    /// An `Array`.
    Array,
    Range,
    /// A `Bag`, a `Mix`, a `Set` or a hash.
    Associative,
    /// Any other.
    Other,
    /// The list a function hands on.
    Values,
}

/// One type object among the arguments of a call.
struct Given<'a> {
    /// Which positional argument it is.
    nth: usize,
    arg: &'a Value,
    invocant: Invocant,
    reading: Reading,
}

/// Whether [`reading`] knows the built-in method `method`.
// Cost: O(1).
pub(super) fn reads_type_objects(method: Symbol) -> bool {
    crate::sym_in!(
        method,
        "head"
            | "tail"
            | "skip"
            | "pick"
            | "pickpairs"
            | "roll"
            | "rotate"
            | "combinations"
            | "from-posix"
            | "batch"
            | "flat"
            | "join"
            | "fmt"
            | "chop"
            | "indent"
            | "words"
            | "lines"
            | "comb"
            | "split"
            | "subst"
            | "substr"
            | "chomp"
    ) || crate::sym_in!(
        method,
        "samecase"
            | "samemark"
            | "samespace"
            | "extension"
            | "starts-with"
            | "ends-with"
            | "contains"
            | "index"
            | "rindex"
            | "indices"
            | "substr-eq"
            | "subbuf"
            | "base"
            | "round"
            | "roots"
            | "log"
            | "exp"
            | "atan2"
            | "polymod"
            | "tree"
            | "rotor"
            | "subbuf-rw"
    ) || super::undefined_receiver_argument::may_read(method)
}

/// What the built-in method `method` does with a type object as its positional
/// argument `at`. `None` when the argument is no count and
/// no text, or the method's own code reads it as rakudo does.
// Cost: O(1).
fn reading(method: Symbol, at: usize, invocant: Invocant) -> Option<Reading> {
    use Reading::*;
    const TWICE: &[&str] = &["Numeric", "Numeric"];
    const THEN_INT: &[&str] = &["Numeric", "Int"];
    if crate::sym_in!(method, "polymod") {
        return Some(Number(&["Numeric"]));
    }
    if crate::sym_in!(method, "substr") {
        return match at {
            0 => Some(IntMethod),
            1 => Some(Number(THEN_INT)),
            _ => None,
        };
    }
    if crate::sym_in!(method, "contains" | "index" | "rindex" | "indices" | "substr-eq") {
        return (at < 2).then_some(Refused);
    }
    if crate::sym_in!(method, "comb" | "split" | "fmt") && at == 1 {
        return Some(if crate::sym_in!(method, "comb") {
            Number(TWICE)
        } else if crate::sym_in!(method, "split") {
            Number(&["Numeric"])
        } else {
            NativeText
        });
    }
    if at > 0 {
        return None;
    }
    if crate::sym_in!(method, "head" | "words" | "lines" | "round") {
        Some(Number(&["Real"]))
    } else if crate::sym_in!(method, "exp" | "log" | "atan2" | "pickpairs") {
        Some(Number(&["Numeric"]))
    } else if crate::sym_in!(method, "tail") {
        // The iterator of a `List` or an `Array` reads the count once more.
        Some(Number(match invocant {
            Invocant::List => THEN_INT,
            Invocant::Array => TWICE,
            _ => &["Numeric"],
        }))
    } else if crate::sym_in!(method, "flat") {
        // The elements of an `Array` are items, and no other type has levels.
        matches!(invocant, Invocant::List | Invocant::Other).then_some(Number(THEN_INT))
    } else if crate::sym_in!(method, "roll") {
        Some(if invocant == Invocant::Range { Integer(OfInt::Zero) } else { Number(THEN_INT) })
    } else if crate::sym_in!(method, "pick") {
        Some(match invocant {
            Invocant::Range => Integer(OfInt::Operand),
            Invocant::Associative => Number(THEN_INT),
            _ => Number(&["Numeric", "UInt"]),
        })
    } else if crate::sym_in!(method, "skip") {
        Some(Integer(match invocant {
            Invocant::Range | Invocant::Associative | Invocant::Values => OfInt::Native,
            _ => OfInt::Skipped,
        }))
    } else if crate::sym_in!(method, "rotate") {
        Some(Integer(OfInt::Native))
    } else if crate::sym_in!(method, "combinations" | "indent" | "base") {
        Some(Integer(OfInt::Operand))
    } else if crate::sym_in!(method, "chop" | "roots" | "tree" | "rotor" | "subbuf-rw") {
        Some(IntMethod)
    } else if crate::sym_in!(method, "split" | "join" | "fmt") {
        Some(Text)
    } else if crate::sym_in!(
        method,
        "batch" | "chomp" | "samecase" | "samemark" | "samespace" | "extension" | "starts-with" | "ends-with" | "subbuf"
            | "subst" | "comb"
    ) {
        Some(Refused)
    } else {
        None
    }
}

/// Which type objects the built-in method `method` leaves out.
// Cost: O(1).
fn leaves(method: Symbol, invocant: Invocant) -> Leaves {
    if crate::sym_in!(method, "log" | "atan2" | "base" | "split" | "fmt")
        || invocant == Invocant::Range && crate::sym_in!(method, "roll")
    {
        Leaves::Uncool
    } else if crate::sym_in!(method, "rotate") {
        Leaves::Parameter("$rotate", "Int(Cool)")
    } else if crate::sym_in!(method, "join") {
        Leaves::Parameter("$separator", "Str(Cool)")
    } else if crate::sym_in!(method, "roots") {
        Leaves::Parameter("$n", "Cool")
    } else {
        Leaves::Mu
    }
}

/// Whether the type `Whatever` stands for a `*` as the first argument of
/// `method`: its candidate takes the type.
// Cost: O(1).
fn takes_whatever(method: Symbol) -> bool {
    crate::sym_in!(
        method,
        "head" | "tail" | "skip" | "pick" | "roll" | "words" | "lines" | "flat" | "indent"
    )
}

/// The name of the type object `value`, or `Nil`; `None` for a value.
// Cost: O(1).
fn type_object_name(value: &Value) -> Option<Symbol> {
    match value.view() {
        ValueView::Package(name) => Some(name),
        ValueView::Nil => Some(crate::sym!("Nil")),
        ValueView::ContainerRef(_) => type_object_name(&value.deref_container()),
        ValueView::Scalar(item) => type_object_name(item),
        _ => None,
    }
}

/// Whether some argument is a type object.
// Cost: O(a) tag probes, a = arguments.
#[inline]
pub(super) fn has_type_object(args: &[Value]) -> bool {
    args.iter().any(|arg| type_object_name(arg).is_some())
}

impl Interpreter {
    /// `args` of the built-in `method` of `target` with each type object read
    /// as the number or the text it stands for; `None` when there is none to
    /// read, and an error where rakudo refuses it. The arguments of a function
    /// are those of the method, without its invocant.
    // Cost: O(a) type checks, a = arguments, plus the warnings and the methods
    // of a class of the program.
    pub(super) fn type_object_arguments(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
        form: Form,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if !reads_type_objects(method) || !has_type_object(args) {
            return Ok(None);
        }
        let target = target.deref_container();
        let mut target = target.descalarize();
        if form == Form::Method && method.as_str() == "from-posix"
            && let ValueView::Package(class) = target.view()
            && self.class_method_owner(class, "from-posix") == crate::sym!("Instant")
        {
            return self.undefined_posix_seconds(args);
        }
        // The methods of `Any:U` and `Cool:U` that go to a list or a text made
        // of the type.
        let made;
        if form == Form::Method
            && target.is_package_value()
            && builtin_type_declares(target, method.as_str())
        {
            if crate::sym_in!(method, "head" | "tail" | "skip" | "pick" | "roll" | "sort" | "combinations") {
                made = Value::array(vec![target.clone()]);
                target = &made;
                if crate::sym_in!(method, "sort") {
                    return Err(builtin_method_no_match(target, method.as_str(), args));
                }
            } else if crate::sym_in!(method, "fmt")
                && let Some(arg) = args.iter().find(|arg| !arg.is_string_pair_value())
                && let Some(name) = type_object_name(arg)
                && name != crate::sym!("Nil")
                && !self.type_matches_value("Cool", &arg.deref_container())
                && !is_punned_role(name)
            {
                return Err(builtin_method_no_match(target, "fmt", args));
            } else if crate::sym_in!(method, "split")
                && self.type_matches_value("Cool", target)
                && !self.type_matches_value("Str", target)
            {
                made = Value::str_from("");
                target = &made;
            }
        }
        if matches!(
            target.view(),
            ValueView::Package(_) | ValueView::Nil | ValueView::Junction { .. }
        ) || !builtin_type_declares(target, method.as_str())
            // The signatures of `IO::Path` are not all in the table.
            && !(Self::is_io_path_value(target)
                && super::undefined_receiver_argument::may_read(method))
            || self.type_matches_value("Supply", target)
        {
            return Ok(None);
        }
        let invocant = if form == Form::Function {
            Invocant::Values
        } else if target.is_range() {
            Invocant::Range
        } else if target.is_quanthash() || matches!(target.view(), ValueView::Hash(_)) {
            Invocant::Associative
        } else if !matches!(target.view(), ValueView::Array(..)) {
            Invocant::Other
        } else if self.type_matches_value("Array", target) {
            Invocant::Array
        } else {
            Invocant::List
        };
        let mut read: Option<Vec<Value>> = None;
        let positional = (0..args.len()).filter(|&at| !matches!(args[at].view(), ValueView::Pair(..)));
        for (nth, at) in positional.enumerate() {
            if type_object_name(&args[at]).is_none() {
                continue;
            }
            let arg = args[at].deref_container().descalarize().clone();
            if form == Form::Method
                && let Some(value) =
                    self.receiver_type_object_argument(target, method, args, nth, &arg)
            {
                read.get_or_insert_with(|| args.to_vec())[at] = value?;
                continue;
            }
            let Some(reading) = reading(method, nth, invocant) else {
                continue;
            };
            if let Some(value) = self.type_object_argument(
                target,
                method,
                args,
                Given { nth, arg: &arg, invocant, reading },
            )? {
                read.get_or_insert_with(|| args.to_vec())[at] = value;
            }
        }
        Ok(read)
    }

    /// The value the type object `given`, one of `args`, stands for; `None`
    /// when the method reads it.
    // Cost: O(1) type checks, plus the warnings and the methods of a class of
    // the program.
    fn type_object_argument(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
        given: Given<'_>,
    ) -> Result<Option<Value>, RuntimeError> {
        let Given { nth, arg, invocant, reading } = given;
        let Some(name) = type_object_name(arg) else {
            return Ok(None);
        };
        let no_candidate = || Err(builtin_method_no_match(target, method.as_str(), args));
        if name == crate::sym!("Whatever")
            && if nth == 0 { takes_whatever(method) } else { crate::sym_in!(method, "substr") }
        {
            return Ok(Some(Value::WHATEVER));
        }
        let nil = arg.is_nil();
        let of_any = nil || self.type_matches_value("Any", arg);
        if nth == 0 {
            // Lists of needles, and those are none.
            if crate::sym_in!(method, "split" | "index" | "rindex" | "contains" | "indices")
                && !nil
                && self.type_matches_value("Positional", arg)
            {
                return match crate::sym_in!(method, "index" | "rindex") {
                    true => self.call_reader(arg, "Str").map(Some),
                    false if crate::sym_in!(method, "split") => Ok(None),
                    false => no_candidate(),
                };
            }
            if crate::sym_in!(method, "subst") && of_any {
                let profile = format!(
                    "{}:U, :g(Any)",
                    crate::value::what_type_name(arg)
                );
                return Err(super::methods_signature_errors::make_multi_no_match_error_detailed(
                    "match", "Str", true, &profile, &[],
                ));
            }
        }
        // Only `Int.base` has a candidate for a `Cool`.
        if crate::sym_in!(method, "base") && !self.type_matches_value("Int", target) {
            return no_candidate();
        }
        let cool = nil || self.type_matches_value("Cool", arg) || is_punned_role(name);
        match leaves(method, invocant) {
            _ if nth > 0 => {}
            Leaves::Uncool if !cool => return no_candidate(),
            Leaves::Parameter(parameter, wanted) if !cool => {
                // `Any.join` coerces what it is given.
                if of_any && crate::sym_in!(method, "join") && matches!(target.view(), ValueView::Seq(_)) {
                    return Ok(None);
                }
                return Err(self.typecheck_binding_parameter_failure(parameter, wanted, arg));
            }
            _ => {}
        }
        if !of_any {
            if nth == 0 && crate::sym_in!(method, "flat") {
                return Err(self.typecheck_binding_parameter_failure("$levels", "Any", arg));
            }
            return no_candidate();
        }
        let shown = crate::value::what_type_name(arg);
        let unboxed = |what: &str| Err(RuntimeError::new(format!("Cannot unbox a type object ({shown}) to {what}.")));
        match reading {
            Reading::Refused => no_candidate(),
            Reading::NativeText => unboxed("a str"),
            Reading::Text => {
                // `Any.join` coerces a type object of `Str` too.
                let coerced = crate::sym_in!(method, "join")
                    && matches!(target.view(), ValueView::Seq(_));
                if self.type_matches_value("Str", arg) && !nil && !coerced {
                    return unboxed("a str");
                }
                self.type_object_reads_as(arg, "Str").map(Some)
            }
            Reading::Number(readers) => {
                if !nil && self.type_matches_value("Real", arg) {
                    return Err(RuntimeError::numeric_uninitialized(&shown));
                }
                let mut number = Value::NIL;
                for reader in readers {
                    number = self.type_object_reads_as(arg, reader)?;
                }
                // A number of parts is no `Complex`.
                if matches!(number.view(), ValueView::Complex(..))
                    && crate::sym_in!(method, "head" | "words" | "lines" | "split")
                {
                    number = Value::int(0);
                }
                Ok(Some(number))
            }
            Reading::Integer(_) | Reading::IntMethod
                if !nil && self.type_matches_value("Int", arg) =>
            {
                match reading {
                    // `Cool.chop` coerces the count, and `Str.chop` takes any.
                    Reading::IntMethod if crate::sym_in!(method, "chop") => {
                        Err(RuntimeError::typed_msg(
                            "X::Multi::Ambiguous",
                            format!(
                                "Ambiguous call to 'chop(Str: {shown})'; these signatures all match:\n  \
                                 (Cool:D $:: Int(Any) $n, *%_)\n  (Str:D $:: $chopping, *%_)"
                            ),
                        ))
                    }
                    // `roots` calls the method of the enum.
                    Reading::IntMethod if shown == "Bool" => {
                        self.call_reader(arg, "Int").map(Some)
                    }
                    Reading::Integer(OfInt::Zero) => Ok(Some(Value::int(0))),
                    Reading::Integer(OfInt::Native) => unboxed("int"),
                    Reading::Integer(OfInt::Skipped) => {
                        Err(RuntimeError::parameter_invalid_concreteness(
                            "Int", &shown, "skip-at-least", "$toskip", true, false,
                        ))
                    }
                    _ => Err(RuntimeError::numeric_uninitialized(&shown)),
                }
            }
            Reading::Integer(_)
                if matches!(shown.as_str(), "Str" | "Num" | "Rat" | "FatRat" | "Complex") =>
            {
                Err(RuntimeError::new(format!(
                    "Cannot create an Int from a '{shown}' type object"
                )))
            }
            Reading::Integer(_) | Reading::IntMethod => {
                // `Range.pick` calls the `UInt` that only a `Cool` has.
                let reader = if !cool && crate::sym_in!(method, "pick") { "UInt" } else { "Int" };
                self.type_object_reads_as(arg, reader).map(Some)
            }
        }
    }

    /// What the coercion method `reader` of the type object `arg` answers.
    // Cost: one warning, or a method of a class of the program.
    pub(super) fn type_object_reads_as(&mut self, arg: &Value, reader: &str) -> Result<Value, RuntimeError> {
        if !arg.is_nil() {
            return self.call_reader(arg, reader);
        }
        let (context, answer) = if reader == "Str" {
            ("string", Value::str_from(""))
        } else {
            ("numeric", Value::int(0))
        };
        let caller_code = self.current_code;
        let answer =
            self.raise_resumable_warning(&format!("Use of Nil in {context} context"), answer);
        self.reconcile_caller_after_internal_dispatch(caller_code);
        answer
    }

    /// The number of repetitions that the type object `count` stands for on the
    /// right of `x` or `xx`; any other value as it is.
    // Cost: O(1), plus the warning or a method of a class of the program.
    pub(crate) fn undefined_repeat_count(
        &mut self,
        op: &str,
        left: &Value,
        count: Value,
    ) -> Result<Value, RuntimeError> {
        if !count.is_nil() && !count.is_package_value() {
            return Ok(count);
        }
        if count.is_nil() || op == "x" && self.type_matches_value("Any", &count) {
            let caller_code = self.current_code;
            let number = self.numify_undefined_operand(count, "Numeric", None);
            self.reconcile_caller_after_internal_dispatch(caller_code);
            return number;
        }
        if !self.type_matches_value("Any", &count) {
            return Err(routine_no_match(&format!("infix:<{op}>"), &[left.clone(), count]));
        }
        let number = self.call_reader(&count, "Num")?;
        if number.is_package_value() {
            let shown = crate::value::what_type_name(&count);
            return Err(RuntimeError::typed_msg(
                "X::Coerce::Impossible",
                format!(
                    "Impossible coercion from '{shown}' into 'Num:D': method Num returned a type object {shown}"
                ),
            ));
        }
        Ok(number)
    }

    /// The arguments of the built-in function `name` with each type object
    /// among them read; see [`Self::type_object_arguments`].
    // Cost: as `type_object_arguments`.
    pub(super) fn type_object_function_arguments(
        &mut self,
        name: Symbol,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if args.len() < 2 || !has_type_object(args) {
            return Ok(None);
        }
        // The count before the list.
        if crate::sym_in!(name, "head" | "tail" | "skip" | "pick" | "roll" | "join" | "split") {
            if type_object_name(&args[0]).is_none() {
                return Ok(None);
            }
            if !args[0].is_nil() && !self.type_matches_value("Any", &args[0].deref_container()) {
                return Err(routine_no_match(name.as_str(), args));
            }
            let list = if crate::sym_in!(name, "split") {
                Value::str_from("")
            } else if crate::sym_in!(name, "pick" | "roll") {
                Value::array(Vec::new())
            } else {
                Value::seq(Vec::new())
            };
            let read = self.type_object_arguments(&list, name, &args[..1], Form::Function)?;
            return Ok(read.map(|mut read| {
                read.extend_from_slice(&args[1..]);
                read
            }));
        }
        if !crate::sym_in!(
            name,
            "combinations" | "words" | "lines" | "chop" | "substr" | "round" | "log" | "exp"
                | "atan2" | "roots" | "expmod"
        ) || type_object_name(&args[0]).is_some()
        {
            return Ok(None);
        }
        let mut read: Option<Vec<Value>> = None;
        for (at, arg) in args.iter().enumerate().skip(1) {
            if type_object_name(arg).is_some()
                && !arg.is_nil()
                && !self.type_matches_value("Any", &arg.deref_container())
            {
                return Err(routine_no_match(name.as_str(), args));
            }
            if crate::sym_in!(name, "roots" | "log")
                && type_object_name(arg).is_some_and(|of| !is_punned_role(of))
                && !arg.is_nil()
                && !self.type_matches_value("Cool", &arg.deref_container())
            {
                return Err(routine_no_match(name.as_str(), args));
            }
            // `expmod` calls the `Int` of what is none.
            if crate::sym_in!(name, "expmod")
                && type_object_name(arg).is_some()
                && !self.type_matches_value("Int", &arg.deref_container())
            {
                let number = self.type_object_reads_as(&arg.deref_container(), "Int")?;
                read.get_or_insert_with(|| args.to_vec())[at] = number;
            }
            // `atan2` has candidates for a `Cool` that call its `Numeric`.
            if at == 1 && crate::sym_in!(name, "atan2") && type_object_name(arg).is_some() {
                let number = self.type_object_reads_as(&arg.deref_container(), "Numeric")?;
                read.get_or_insert_with(|| args.to_vec())[at] = number;
            }
        }
        if read.is_some() || crate::sym_in!(name, "expmod") {
            return Ok(read);
        }
        // `combinations(3, $n)` chooses from the first three numbers.
        let list = Value::array(Vec::new());
        let target = if crate::sym_in!(name, "combinations") { &list } else { &args[0] };
        let answer = self.type_object_arguments(target, name, &args[1..], Form::Function)?;
        Ok(answer.map(|answer| {
            let mut read = vec![args[0].clone()];
            read.extend(answer);
            read
        }))
    }
}

/// Whether the role `name` puns to a `Cool` where a parameter coerces it.
// Cost: O(1).
fn is_punned_role(name: Symbol) -> bool {
    crate::sym_in!(name, "Numeric" | "Real" | "Callable" | "IO")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn every_method_that_is_read_is_named_as_one() {
        for name in ["head", "substr", "polymod", "chomp", "fmt", "contains", "roots"] {
            let method = Symbol::intern(name);
            assert!(reads_type_objects(method), "{name}");
            assert!(reading(method, 0, Invocant::List).is_some(), "{name}");
        }
        let grep = Symbol::intern("grep");
        assert!(!reads_type_objects(grep));
        assert_eq!(reading(grep, 0, Invocant::List), None);
        assert_eq!(reading(Symbol::intern("head"), 1, Invocant::List), None);
    }
}
