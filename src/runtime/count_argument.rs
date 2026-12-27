//! The arguments a built-in reads as a count or a position (`$n` of
//! `.head($n)`, `$from` of `.substr($from)`), when they are no `Real`.
//!
//! Rakudo coerces such an argument with `.Int`: a `Complex` without an
//! imaginary part and a string that spells a number stand for that number, and
//! any other `Complex` or string is refused (#23961). A list stands for the
//! number of its elements (#24411).

use super::Interpreter;
use super::object_argument::{is_object, reads_objects};
use crate::symbol::Symbol;
use crate::value::{RuntimeError, Value, ValueView};

/// What an imaginary part may be off zero by where no `$*TOLERANCE` is at hand.
const TOLERANCE: f64 = 1e-15;

/// The `Complex` parts of `value` (a `Complex` or a `ComplexStr`).
// Cost: O(1).
fn complex_parts(value: &Value) -> Option<(f64, f64)> {
    match value.view() {
        ValueView::Complex(re, im) => Some((re, im)),
        // A slice holds the variables it was written with as their cells.
        ValueView::ContainerRef(_) => complex_parts(&value.deref_container()),
        ValueView::Mixin(inner, mixins)
            if crate::value::types::allomorph_type_name(inner, mixins).is_some() =>
        {
            complex_parts(inner)
        }
        _ => None,
    }
}

/// The real number a `Complex` count or position stands for; `None` for every
/// other value. One with an imaginary part is refused as no `target`.
// Cost: O(1).
pub(crate) fn complex_as_real(value: &Value, target: &str) -> Result<Option<Value>, RuntimeError> {
    real_part(value, target, |im| im.abs() <= TOLERANCE)
}

/// [`complex_as_real`], where `negligible` says which imaginary part is none.
// Cost: O(1) plus `negligible`.
fn real_part(
    value: &Value,
    target: &str,
    negligible: impl FnOnce(f64) -> bool,
) -> Result<Option<Value>, RuntimeError> {
    let Some((re, im)) = complex_parts(value) else {
        return Ok(None);
    };
    if negligible(im) {
        return Ok(Some(Value::num(re)));
    }
    Err(crate::builtins::methods_0arg::complex_not_real_error(
        re, im, target, value,
    ))
}

/// The number a count that is a `Complex`, a string or a `Bool` stands for;
/// `None` for every other value.
// Cost: O(n), n = length of a string; O(1) otherwise.
pub(crate) fn count_as_real(value: &Value) -> Result<Option<Value>, RuntimeError> {
    match value.view() {
        ValueView::Bool(b) => Ok(Some(Value::int(i64::from(b)))),
        ValueView::Str(s) => {
            crate::runtime::utils::check_str_numeric(value)?;
            let Some(number) = crate::runtime::str_numeric::parse_raku_str_to_numeric(&s) else {
                return Ok(None);
            };
            Ok(Some(complex_as_real(&number, "Int")?.unwrap_or(number)))
        }
        // The gap of `.rotor("2" => "1")`.
        ValueView::ValuePair(count, gap) => {
            let (new_count, new_gap) = (count_as_real(count)?, count_as_real(gap)?);
            if new_count.is_none() && new_gap.is_none() {
                return Ok(None);
            }
            Ok(Some(Value::value_pair(
                new_count.unwrap_or_else(|| count.clone()),
                new_gap.unwrap_or_else(|| gap.clone()),
            )))
        }
        _ => complex_as_real(value, "Int"),
    }
}

/// Whether `value` is a list, which as a count stands for its elements.
// Cost: O(1).
fn is_list(value: &Value) -> bool {
    match value.view() {
        ValueView::ContainerRef(_) => is_list(&value.deref_container()),
        ValueView::Scalar(item) => is_list(item),
        ValueView::Array(..)
        | ValueView::Seq(_)
        | ValueView::LazyList(_)
        | ValueView::Hash(_)
        | ValueView::Set(..)
        | ValueView::Bag(..)
        | ValueView::Mix(..) => true,
        _ => value.is_range(),
    }
}

/// Whether `routine` takes a list for its count, but no Set, Bag or Mix: its
/// parameter is a `Cool` one.
// Cost: O(1).
fn refuses_quanthash(routine: Symbol) -> bool {
    crate::sym_in!(routine, "pick" | "roll" | "roots" | "base")
}

/// Whether the argument `at` (counted from the first count) of `routine` may be
/// a Range that is no count: the part `.substr` takes, the sizes of
/// `.combinations`.
// Cost: O(1).
fn takes_range(routine: Symbol, at: usize) -> bool {
    at == 0 && crate::sym_in!(routine, "substr" | "combinations")
}

/// Whether the built-in method `method` reads the value of each positional
/// argument, so that an unhandled `Failure` among them throws (#24096). A method
/// that stores an argument, calls it or matches against it is not one.
// Cost: O(1).
fn reads_values(method: Symbol) -> bool {
    method_reads(method).is_some()
        || crate::sym_in!(
            method,
            "contains"
                | "starts-with"
                | "ends-with"
                | "index"
                | "rindex"
                | "indices"
                | "substr-eq"
                | "comb"
                | "split"
                | "subst"
                | "words"
                | "lines"
                | "samecase"
                | "samemark"
                | "parse-base"
                | "join"
                | "flat"
                | "batch"
        )
        || crate::sym_in!(
            method,
            "log" | "exp"
                | "atan2"
                | "polymod"
                | "expmod"
                | "Rat"
                | "FatRat"
                | "subbuf"
                | "allocate"
                | "from-posix"
        )
}

/// Whether the built-in function `name` reads the value of each argument.
/// Of the routines that take a list only the count before it is read.
// Cost: O(1).
fn function_reads_values(name: Symbol) -> bool {
    crate::sym_in!(
        name,
        "substr"
            | "index"
            | "rindex"
            | "indices"
            | "substr-eq"
            | "samecase"
            | "chop"
            | "indent"
            | "words"
            | "lines"
            | "log"
            | "exp"
            | "atan2"
            | "round"
            | "roots"
            | "expmod"
            | "srand"
    )
}

/// Whether `value` is a `Failure`, handled or not.
// Cost: O(1).
fn is_failure(value: &Value) -> bool {
    crate::value::failure_class::is_failure_value(value)
}

/// The `Int` that the index `arg` of a list's `AT-POS` stands for when it is
/// one by its type: `True`, an enum value, `1 but R`, `<1>`.
// Cost: O(1).
fn list_index(target: &Value, arg: &Value) -> Option<Value> {
    if !matches!(
        target.deref_container().descalarize().view(),
        ValueView::Array(..)
            | ValueView::Seq(_)
            | ValueView::HyperSeq(_)
            | ValueView::RaceSeq(_)
            | ValueView::Slip(_)
            | ValueView::LazyList(_)
    ) {
        return None;
    }
    let mut arg = arg;
    while let ValueView::Mixin(inner, _) = arg.view() {
        if matches!(inner.view(), ValueView::Int(_)) {
            return Some(inner.as_ref().clone());
        }
        arg = inner;
    }
    crate::builtins::method_table::index_arg::int_of(arg)
}

/// Whether `value` has the methods of `Int`: `True`, an enum value, `<42>`.
// Cost: O(1).
fn is_int(value: &Value) -> bool {
    match value.view() {
        ValueView::Int(_) | ValueView::BigInt(_) => true,
        ValueView::Mixin(inner, _) => is_int(inner),
        _ => crate::builtins::method_table::index_arg::int_of(value).is_some(),
    }
}

/// Whether `target` is a `Seq` or a `Slip`, which has no `AT-POS` and no
/// `EXISTS-POS` for an index that is no `Int`.
// Cost: O(1).
fn is_seq_like(target: &Value) -> bool {
    matches!(
        target.deref_container().descalarize().view(),
        ValueView::Seq(_) | ValueView::HyperSeq(_) | ValueView::RaceSeq(_) | ValueView::Slip(_)
    )
}

/// Whether some argument is one a count has to be read from.
// Cost: O(a) tag probes, a = arguments.
#[inline]
pub(crate) fn may_need_reading(args: &[Value]) -> bool {
    args.iter().any(|arg| {
        matches!(
            arg.view(),
            ValueView::Complex(..)
                | ValueView::Str(_)
                | ValueView::Bool(_)
                | ValueView::Enum { .. }
                | ValueView::Mixin(..)
                | ValueView::ValuePair(..)
        ) || is_list(arg)
            || is_object(arg)
    })
}

/// Whether a call of the built-in method `method`, one of [`reads_counts`],
/// has to take the full path for `args`: a `Failure` among them throws, and a
/// method with a count reads it, also from an object. The text that `index` or `contains` looks for
/// is neither.
// Cost: O(a) tag probes, a = arguments.
#[inline]
pub(crate) fn call_must_read(method: Symbol, args: &[Value]) -> bool {
    may_need_reading(args)
        && (method_reads(method).is_some()
            || method_limit(method).is_some() && args.iter().any(is_list)
            || args
                .iter()
                .any(|arg| is_failure(arg) || super::object_argument::is_read(method, arg)))
        || super::refused_argument::may_refuse(method, args)
}

/// Whether an argument is a named one.
// Cost: O(1).
fn is_named(arg: &Value) -> bool {
    matches!(arg.view(), ValueView::Pair(..))
}

/// How a built-in method reads its positional arguments.
#[derive(Clone, Copy)]
enum Reads {
    /// All of them are counts, when there are no more than `n`.
    Counts(usize),
    /// The only one is a position or a scale, for which only a `Complex` is read
    /// here, as this type.
    Real(&'static str),
}

/// What [`Interpreter::method_counts`] reads for `method`.
// Cost: O(1).
fn method_reads(method: Symbol) -> Option<Reads> {
    if crate::sym_in!(method, "substr") {
        Some(Reads::Counts(2))
    } else if crate::sym_in!(method, "rotor") {
        Some(Reads::Counts(usize::MAX))
    } else if crate::sym_in!(
        method,
        "head"
            | "tail"
            | "skip"
            | "pick"
            | "roll"
            | "grab"
            | "rotate"
            | "combinations"
            | "indent"
            | "chop"
            | "roots"
    ) {
        Some(Reads::Counts(1))
    } else if crate::sym_in!(method, "AT-POS" | "EXISTS-POS" | "DELETE-POS" | "base") {
        Some(Reads::Real("Int"))
    } else if crate::sym_in!(method, "round") {
        Some(Reads::Real("Real"))
    } else {
        None
    }
}

/// Which positional argument of the built-in method `method` says how many
/// parts of a text to give. Only a list is read there.
// Cost: O(1).
fn method_limit(method: Symbol) -> Option<usize> {
    if crate::sym_in!(method, "words" | "lines") {
        Some(0)
    } else if crate::sym_in!(method, "comb" | "split") {
        Some(1)
    } else {
        None
    }
}

/// Whether the built-in method `method` has arguments that
/// [`Interpreter::method_counts`] reads or refuses.
// Cost: O(1).
pub(crate) fn reads_counts(method: Symbol) -> bool {
    reads_values(method) || reads_objects(method) || super::refused_argument::judges(method)
}

/// Intern every name the lists behind [`reads_counts`] compare with, so that
/// [`name_reads_counts`] can tell the other names without interning them.
// Cost: O(l), l = names listed.
pub(crate) fn intern_count_readers() {
    // A name on no list is compared with all of them.
    reads_counts(crate::sym!(""));
}

/// [`reads_counts`] of the method `name`, after [`intern_count_readers`]: a
/// name that nothing interned is on no list (#24444).
// Cost: O(1).
pub(crate) fn name_reads_counts(name: &str) -> bool {
    let reads = Symbol::lookup(name).is_some_and(reads_counts);
    debug_assert_eq!(reads, reads_counts(Symbol::intern(name)), "{name}");
    reads
}

/// Whether `value` is a `Complex`, or a string that is the text of one.
// Cost: O(1); O(t) for a string of t bytes.
fn reads_as_complex(value: &Value) -> bool {
    let value = value.deref_container();
    let value = value.descalarize();
    match value.view() {
        ValueView::Str(_) => {
            complex_parts(&crate::runtime::utils::coerce_to_numeric(value.clone())).is_some()
        }
        _ => complex_parts(value).is_some(),
    }
}

impl Interpreter {
    /// The real number a `Complex` stands for under `$*TOLERANCE`; see
    /// [`complex_as_real`].
    // Cost: O(1); O(d) for a `Complex`, d = caller-stack depth.
    fn complex_count(&self, value: &Value, target: &str) -> Result<Option<Value>, RuntimeError> {
        real_part(value, target, |im| self.complex_im_is_negligible(im))
    }

    /// The number of elements of the list `value` as a count of `routine`; `None`
    /// for any other value and for a list without an end.
    // Cost: O(1), but reads a Seq that has not been read yet.
    fn list_count(
        &mut self,
        routine: Symbol,
        value: &Value,
    ) -> Result<Option<Value>, RuntimeError> {
        if !is_list(value) {
            return Ok(None);
        }
        let list = value.deref_container().deitemize_element();
        if list.is_quanthash() && refuses_quanthash(routine) {
            return Ok(None);
        }
        self.read_unread_seq(&list)?;
        if crate::builtins::methods_0arg::is_value_lazy(&list) {
            return Ok(None);
        }
        match crate::builtins::sampling::list_count(&list) {
            Some(count) => Ok(Some(count)),
            None => Ok(Self::parse_repeat_count(&list)?.map(Value::int)),
        }
    }

    /// `args` of `routine` with the positional ones at `positions` read as
    /// numbers; `None` when none of them needs it.
    // Cost: O(a), a = arguments, plus the length of the strings read and the
    // Seqs read.
    fn read_counts(
        &mut self,
        routine: Symbol,
        args: &[Value],
        positions: std::ops::Range<usize>,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let mut read: Option<Vec<Value>> = None;
        let positional = (0..args.len()).filter(|&at| !is_named(&args[at]));
        let counts = positional.skip(positions.start).take(positions.len());
        for (nth, at) in counts.enumerate() {
            // `Instant.from-posix` reads its `floor` as a native integer,
            // which that of a `Complex` is not.
            if nth == 0 && routine == crate::sym!("from-posix") && reads_as_complex(&args[at]) {
                return Err(RuntimeError::new(
                    "This type cannot unbox to a native integer: P6opaque, Complex",
                ));
            }
            let mut number = self.complex_count(&args[at], "Int")?;
            // Only `.rotor` reads a pair, as a length and a gap.
            let is_pair = matches!(args[at].view(), ValueView::ValuePair(..));
            if number.is_none() && (!is_pair || routine == crate::sym!("rotor")) {
                number = count_as_real(&args[at])?;
            }
            // `.rotor` takes its lists apart.
            if number.is_none()
                && routine != crate::sym!("rotor")
                && !(takes_range(routine, nth)
                    && args[at].deref_container().deitemize_element().is_range())
            {
                number = self.list_count(routine, &args[at])?;
            }
            if let Some(number) = number {
                read.get_or_insert_with(|| args.to_vec())[at] = number;
            }
        }
        Ok(read)
    }

    /// The arguments of the built-in method `method` with its counts read as
    /// numbers; `None` when they can stay as they are.
    // Cost: O(a), a = arguments, plus the length of the strings read and the
    // methods called on objects.
    pub(crate) fn method_counts(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if args.is_empty() {
            return Ok(None);
        }
        // An object with a role mixed in runs its class's own method
        // (`$type.^join(...)` after `$type.HOW does role { ... }`).
        if self.mixin_inner_instance_has_user_method(target, method.as_str()) {
            return Ok(None);
        }
        if super::refused_argument::may_refuse(method, args)
            && !args.iter().any(is_failure)
        {
            let defined =
                self.type_object_arguments(target, method, args, super::undefined_argument::Form::Method)?;
            if defined.is_some() {
                return Ok(defined);
            }
            if let Some(refusal) = self.argument_refusal(target, method, args) {
                return Err(refusal);
            }
            // A class of the program coerces its own arguments.
            let receiver = target.deref_container();
            let takes_cool = (!matches!(receiver.view(), ValueView::Package(_))
                || method == crate::sym!("head"))
                // Only `Int.base` has a candidate for a `Cool`.
                && (method != crate::sym!("base") || is_int(&receiver))
                && super::methods_signature_errors::builtin_type_declares(
                    &receiver,
                    method.as_str(),
                );
            if takes_cool && let Some(read) = self.list_argument(method, args)?
            {
                return Ok(Some(read));
            }
        }
        if !may_need_reading(args) {
            return Ok(None);
        }
        if args.iter().any(is_failure)
            && reads_values(method)
            && (!matches!(target.view(), ValueView::Instance { .. })
                || Self::is_buf_value(target))
        {
            args.iter().try_for_each(Self::unhandled_failure_error)?;
        }
        let reads = method_reads(method);
        let limit = method_limit(method);
        if reads.is_none() && limit.is_none() && !reads_objects(method) {
            return Ok(None);
        }
        // An `is rw` or `\SELF` invocant arrives as its container.
        if matches!(
            target.deref_container().view(),
            ValueView::Instance { .. } | ValueView::Package(_) | ValueView::Mixin(..)
        ) {
            return Ok(None);
        }
        // Only `Int.base` has a candidate for a `Cool`.
        if method == crate::sym!("base") && !matches!(target.view(), ValueView::Int(_) | ValueView::BigInt(_)) {
            return Ok(None);
        }
        let objects = self.object_counts(target, method, args, 0)?;
        let args = objects.as_deref().unwrap_or(args);
        let positional = args.iter().filter(|arg| !is_named(arg)).count();
        let read = match reads {
            Some(Reads::Counts(n)) if positional <= n => self.read_counts(method, args, 0..n)?,
            Some(Reads::Real(wanted)) if args.len() == 1 => {
                let mut number = self.complex_count(&args[0], wanted)?;
                if number.is_none() {
                    number = if crate::sym_in!(method, "base" | "round") {
                        self.list_count(method, &args[0])?
                    } else {
                        list_index(target, &args[0])
                    };
                    if number.is_none() && is_seq_like(target) {
                        number = self.seq_index(method, &args[0])?;
                    }
                }
                number.map(|number| vec![number])
            }
            _ => match limit {
                Some(at) => self.read_limit(method, args, at)?,
                None => None,
            },
        };
        Ok(read.or(objects))
    }

    /// The position of a `Seq` or a `Slip` that `index`, which is no `Int`,
    /// stands for in `method`. Without a candidate for it, `EXISTS-POS` asks
    /// the one item that every value is, whose only position is 0.
    // Cost: O(1) plus the length of a string or of an unread Seq.
    fn seq_index(&mut self, method: Symbol, index: &Value) -> Result<Option<Value>, RuntimeError> {
        let exists = method == crate::sym!("EXISTS-POS");
        let value = index.deref_container();
        if exists && matches!(value.view(), ValueView::ValuePair(..)) {
            return Err(super::methods_signature_errors::builtin_method_no_match(&value, "Int", &[]));
        }
        let mut number = self.list_count(method, index)?;
        if !exists || matches!(value.view(), ValueView::Int(_)) {
            return Ok(number);
        }
        if number.is_none() {
            number = count_as_real(index)?;
        }
        let number = number.unwrap_or(value);
        let is_first = match number.view() {
            ValueView::Int(n) => n == 0,
            ValueView::Num(n) => n.trunc() == 0.0,
            ValueView::Rat(n, d) if d != 0 => n / d == 0,
            _ => return Ok(None),
        };
        Ok(Some(Value::int(if is_first { 0 } else { -1 })))
    }

    /// `args` of `routine` with a list as the positional one at `limit` read as
    /// the number of its elements; `None` for any other argument there.
    // Cost: O(a), a = arguments, plus reading a Seq that has not been read yet.
    fn read_limit(
        &mut self,
        routine: Symbol,
        args: &[Value],
        limit: usize,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        let Some(at) = (0..args.len()).filter(|&at| !is_named(&args[at])).nth(limit) else {
            return Ok(None);
        };
        Ok(self.list_count(routine, &args[at])?.map(|count| {
            let mut read = args.to_vec();
            read[at] = count;
            read
        }))
    }

    /// The arguments of a method call that no user method takes, with the
    /// counts of a built-in read as numbers: once, before the lanes that may
    /// answer the call are tried in turn.
    // Cost: O(a) tag probes, a = arguments, for a call without a count to
    // read; else as `method_counts`.
    #[inline]
    pub(crate) fn counts_read_ahead(
        &mut self,
        target: &Value,
        method: Symbol,
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        if !(args.iter().any(is_object) || super::refused_argument::may_refuse(method, &args))
            || !call_must_read(method, &args)
            || self.native_lever_a_user_override_sym(target, method)
        {
            return Ok(args);
        }
        Ok(self.method_counts(target, method, &args)?.unwrap_or(args))
    }

    /// The arguments of the built-in function `name` with its counts read as
    /// numbers; `None` when they can stay as they are.
    // Cost: O(a), a = arguments, plus the length of the strings read and the
    // methods called on objects.
    pub(crate) fn function_counts(
        &mut self,
        name: Symbol,
        args: &[Value],
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if args.iter().any(is_failure) && function_reads_values(name) {
            args.iter().try_for_each(Self::unhandled_failure_error)?;
        }
        if let Some(read) = self.type_object_function_arguments(name, args)? {
            return Ok(Some(read));
        }
        let bound = self.bind_core_candidate(name, args)?;
        let args = bound.as_deref().unwrap_or(args);
        if args.len() < 2 || !may_need_reading(args) {
            return Ok(bound);
        }
        let positions = if crate::sym_in!(name, "substr") {
            1..3
        } else if crate::sym_in!(name, "chop" | "combinations" | "indent") {
            1..2
        } else if crate::sym_in!(name, "head" | "tail" | "skip" | "pick" | "roll") {
            0..1
        } else if crate::sym_in!(name, "words" | "lines") {
            return Ok(self.read_limit(name, args, 1)?.or(bound));
        } else if crate::sym_in!(name, "comb" | "split") {
            // The matcher comes before the text.
            let mut args = args.to_vec();
            let matcher = self.object_counts(&args[1].clone(), name, &args[..1], 0)?;
            let read = matcher.is_some();
            args.splice(..1, matcher.unwrap_or_else(|| args[..1].to_vec()));
            return Ok(self
                .read_limit(name, &args, 2)?
                .or_else(|| read.then_some(args))
                .or(bound));
        } else if crate::sym_in!(
            name,
            "index" | "rindex" | "indices" | "contains" | "starts-with" | "ends-with" | "samecase"
        ) {
            return Ok(self.object_counts(&args[0].clone(), name, args, 1)?.or(bound));
        } else {
            return Ok(bound);
        };
        for count in args.iter().skip(positions.start).take(positions.len()) {
            Self::unhandled_failure_error(count)?;
        }
        let objects = self.object_counts(&args[0], name, args, positions.start)?;
        let read = self.read_counts(name, objects.as_deref().unwrap_or(args), positions)?;
        Ok(read.or(objects).or(bound))
    }

    /// A `[ ]` subscript with each `Complex`, alone or in a slice, read as the
    /// position it stands for.
    // Cost: O(k), k = elements of a list subscript.
    pub(crate) fn complex_subscript(&self, index: Value) -> Result<Value, RuntimeError> {
        Self::unhandled_failure_error(&index)?;
        let position = |value: &Value| {
            self.complex_count(value, "Int")
                .map(|real| real.map(|number| Value::int(super::to_int(&number))))
        };
        if let ValueView::Array(items, kind) = index.view() {
            for item in items.iter() {
                Self::unhandled_failure_error(&item.deref_container())?;
            }
            if kind.is_itemized() || !items.iter().any(|item| complex_parts(item).is_some()) {
                return Ok(index);
            }
            let read: Result<Vec<Value>, RuntimeError> = items
                .iter()
                .map(|item| Ok(position(item)?.unwrap_or_else(|| item.clone())))
                .collect();
            return Ok(Value::array(read?));
        }
        Ok(position(&index)?.unwrap_or(index))
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_text_argument_keeps_a_search_on_its_fast_lane() {
        let text = [Value::str("x".to_string())];
        for name in ["index", "rindex", "contains", "starts-with", "split"] {
            let method = Symbol::intern(name);
            assert!(reads_counts(method), "{name} throws a Failure");
            assert!(!call_must_read(method, &text), "{name}");
        }
        for name in ["head", "substr", "rotate"] {
            assert!(call_must_read(Symbol::intern(name), &text), "{name}");
        }
        assert!(!call_must_read(Symbol::intern("head"), &[Value::int(2)]));
    }
}
