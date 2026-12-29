//! An object given where a built-in reads a number (#24272).
//!
//! Rakudo coerces a count or a position with a method of the argument itself:
//! `"abc".substr($obj)` calls `$obj.Int`, `(1..5).head($obj)` `$obj.Real`. The
//! pure code of the built-ins cannot call it, so the number is put in the place
//! of the object before they run ([`super::count_argument`]).

use super::*;
use crate::value::container_read::read_operand;

/// What a built-in does with an object among its positional arguments.
#[derive(Clone, Copy, PartialEq)]
enum ObjectArg {
    /// Calls these methods of it, one after the other. The answer of the last
    /// is the number, but an infinite one ends the row.
    Reads(&'static [&'static str]),
    /// Takes a `Cool` only, as one of its candidates.
    CoolCandidate,
    /// Searches for its string. A `Cool` is one of its candidates, and nothing
    /// else unless the row says `any`.
    Needle { any: bool },
    /// Matches against it: it takes a `Cool` for its string, and nothing else.
    Matcher,
    /// Takes an `Int` only.
    IntOnly,
    /// Takes a `Cool` only, in the parameter of this name.
    CoolParameter(&'static str),
}

/// How a number of elements to take is read.
const LIMIT: &[&str] = &["Real", "Numeric", "Int"];

/// What the built-in method `method` does with an object as its positional
/// argument `at`; `None` when it is no count or position.
// Cost: O(1).
fn object_arg(method: Symbol, at: usize) -> Option<ObjectArg> {
    use ObjectArg::{CoolCandidate, CoolParameter, IntOnly, Matcher, Needle, Reads};
    if crate::sym_in!(method, "substr") {
        return match at {
            0 => Some(Reads(&["Int"])),
            1 => Some(Reads(&["Numeric", "Int"])),
            _ => None,
        };
    }
    if crate::sym_in!(method, "rotor") {
        return Some(Reads(LIMIT));
    }
    if crate::sym_in!(method, "comb") {
        return match at {
            0 => Some(Matcher),
            1 => Some(Reads(&["Real", "Int"])),
            _ => None,
        };
    }
    if crate::sym_in!(method, "split") {
        return match at {
            0 => Some(Matcher),
            1 => Some(Reads(&["Real", "Numeric"])),
            _ => None,
        };
    }
    if crate::sym_in!(method, "polymod") {
        return Some(Reads(&["Real"]));
    }
    if crate::sym_in!(method, "index" | "rindex" | "contains" | "indices") {
        return match at {
            0 => Some(Needle { any: false }),
            1 => Some(CoolCandidate),
            _ => None,
        };
    }
    if crate::sym_in!(method, "substr-eq") {
        return match at {
            0 => Some(Needle { any: true }),
            1 => Some(Reads(&["Int"])),
            _ => None,
        };
    }
    if at > 0 {
        return None;
    }
    if crate::sym_in!(
        method,
        "starts-with"
            | "ends-with"
            | "subst"
            | "subst-mutate"
            | "match"
            | "samecase"
            | "samemark"
            | "samespace"
            | "chomp"
    ) {
        return Some(Needle { any: false });
    }
    if crate::sym_in!(
        method,
        "chop" | "indent" | "skip" | "combinations" | "AT-POS"
    ) {
        Some(Reads(&["Int"]))
    } else if crate::sym_in!(method, "head" | "tail" | "words" | "lines") {
        Some(Reads(LIMIT))
    } else if crate::sym_in!(method, "round") {
        Some(Reads(&["Real"]))
    } else if crate::sym_in!(method, "pick") {
        Some(Reads(&["Numeric", "UInt"]))
    } else if crate::sym_in!(method, "roll") {
        Some(Reads(&["Numeric", "Int"]))
    } else if crate::sym_in!(method, "exp") {
        Some(Reads(&["Numeric"]))
    } else if crate::sym_in!(method, "roots") {
        Some(CoolParameter("$n"))
    } else if crate::sym_in!(method, "rotate") {
        Some(CoolParameter("$rotate"))
    } else if crate::sym_in!(method, "batch") {
        Some(IntOnly)
    } else {
        None
    }
}

/// Whether the built-in method `method` reads a number from some object.
// Cost: O(1).
pub(super) fn reads_objects(method: Symbol) -> bool {
    object_arg(method, 0).is_some() || object_arg(method, 1).is_some()
}

/// Whether `value` is an object, or a `count => gap` pair with one.
// Cost: O(1).
#[inline]
pub(super) fn is_object(value: &Value) -> bool {
    match value.view() {
        ValueView::Instance { .. } => true,
        ValueView::Mixin(inner, _) => matches!(inner.view(), ValueView::Instance { .. }),
        ValueView::ContainerRef(_) => is_object(&value.deref_container()),
        ValueView::ValuePair(count, gap) => is_object(count) || is_object(gap),
        _ => false,
    }
}

/// Whether the built-in method `method` reads something from the argument
/// `arg`: an object, or for `split` a list of strings with one.
// Cost: O(1), but O(n) for the n strings of `split`.
pub(super) fn is_read(method: Symbol, arg: &Value) -> bool {
    if arg.is_array_view_value() {
        // Other threads may restructure the list: it is read from a copy.
        return crate::sym_in!(method, "split")
            && matches!(
                read_operand(arg.clone()).view(),
                ValueView::Array(items, _) if holds_object(&items)
            );
    }
    is_object(arg) && reads_objects(method)
}

/// Whether a list subscript has an object in it, at any depth.
// Cost: O(n), n = elements.
fn holds_object(items: &[Value]) -> bool {
    items.iter().any(|item| {
        let item = item.deref_container();
        match item.view() {
            ValueView::Array(nested, kind) => !kind.is_itemized() && holds_object(&nested),
            _ => is_object(&item),
        }
    })
}

impl Interpreter {
    /// The arguments of the built-in `method` with each object read as the
    /// number it stands for; `None` when there is none. `args[skip]` is the
    /// first argument of the method: a function has its invocant before it.
    // Cost: O(a), a = arguments, plus the methods called.
    pub(super) fn object_counts(
        &mut self,
        target: &Value,
        method: Symbol,
        args: &[Value],
        skip: usize,
    ) -> Result<Option<Vec<Value>>, RuntimeError> {
        if !args.iter().any(|arg| is_read(method, arg)) {
            return Ok(None);
        }
        let mut read: Option<Vec<Value>> = None;
        let mut position = 0;
        for (at, arg) in args.iter().enumerate().skip(skip) {
            if matches!(arg.view(), ValueView::Pair(..)) {
                continue;
            }
            let known = object_arg(method, position);
            position += 1;
            // The strings `split` takes in a list.
            if known == Some(ObjectArg::Matcher)
                && let list = read_operand(arg.clone())
                && let ValueView::Array(items, _) = list.view()
                && holds_object(&items)
            {
                let mut texts = Vec::with_capacity(items.len());
                for item in items.iter() {
                    texts.push(if is_object(item) {
                        self.text_of_object(item)?
                    } else {
                        item.clone()
                    });
                }
                read.get_or_insert_with(|| args.to_vec())[at] = Value::array(texts);
                continue;
            }
            let Some(known) = known.filter(|_| is_object(arg)) else {
                continue;
            };
            let number = match known {
                // A list is its elements, and a routine is called.
                ObjectArg::Needle { .. } | ObjectArg::Matcher
                    if self.type_matches_value("Iterable", arg)
                        || self.type_matches_value("Callable", arg)
                        || crate::value::failure_class::is_failure_value(arg) =>
                {
                    continue;
                }
                // `.comb` takes an `Int` for a count.
                ObjectArg::Matcher
                    if method == crate::sym!("comb")
                        && crate::value::numeric_payload::numeric_subclass_payload(arg)
                            .is_some_and(|number| self.type_matches_value("Int", &number)) =>
                {
                    self.number_of_object(arg, &["Int"])?
                }
                ObjectArg::Needle { any: true } => self.text_of_object(arg)?,
                ObjectArg::Needle { any: false } | ObjectArg::Matcher
                    if self.type_matches_value("Cool", arg) =>
                {
                    self.text_of_object(arg)?
                }
                // The object of a class derived from `Int`; others are refused.
                ObjectArg::IntOnly => {
                    match crate::value::numeric_payload::numeric_subclass_payload(arg) {
                        Some(number) => number,
                        None => continue,
                    }
                }
                ObjectArg::Reads(readers) => self.number_of_object(arg, readers)?,
                _ if self.type_matches_value("Cool", arg) => self.number_of_object(arg, &["Int"])?,
                ObjectArg::CoolParameter(name) => {
                    return Err(self.typecheck_binding_parameter_failure(name, "Int(Cool)", arg));
                }
                ObjectArg::CoolCandidate | ObjectArg::Needle { .. } | ObjectArg::Matcher => {
                    // `subst` hands its matcher to `match`.
                    let is_subst = crate::sym_in!(method, "subst" | "subst-mutate");
                    let profile = if is_subst {
                        self.format_call_arg_profile(&args[at..=at]) + ", :g(Any)"
                    } else {
                        self.format_call_arg_profile(args)
                    };
                    return Err(methods_signature_errors::make_builtin_method_no_match_error(
                        target,
                        if is_subst { "match" } else { method.as_str() },
                        &profile,
                    ));
                }
            };
            // A routine, or a list, is the built-in's to deal with.
            if is_object(&number) {
                continue;
            }
            read.get_or_insert_with(|| args.to_vec())[at] = number;
        }
        Ok(read)
    }

    /// The string the object `value` stands for as something to search for: an
    /// object of a class derived from `Str` is one, and any other gives its
    /// `.Str`.
    // Cost: O(1) besides the `Str` method.
    pub(crate) fn text_of_object(&mut self, value: &Value) -> Result<Value, RuntimeError> {
        if value.is_container_ref() {
            return self.text_of_object(&value.deref_container());
        }
        if let Some(text) = super::str_subclass_payload(value) {
            return Ok(text);
        }
        let text = self.call_reader(value, "Str")?;
        Ok(super::str_subclass_payload(&text).unwrap_or(text))
    }

    /// The number the object `value` stands for: what the last of its methods
    /// `readers` answers. A list or a routine is no number and stays.
    // Cost: O(1) type checks, plus the methods called.
    fn number_of_object(
        &mut self,
        value: &Value,
        readers: &[&str],
    ) -> Result<Value, RuntimeError> {
        if value.is_container_ref() {
            return self.number_of_object(&value.deref_container(), readers);
        }
        if let ValueView::ValuePair(count, gap) = value.view() {
            let count = self.number_of_object(count, readers)?;
            let gap = self.number_of_object(gap, &["Int"])?;
            return Ok(Value::value_pair(count, gap));
        }
        if let Some(payload) = crate::value::numeric_payload::numeric_subclass_payload(value) {
            return Ok(payload);
        }
        if !is_object(value)
            || crate::value::failure_class::is_failure_value(value)
            || self.type_matches_value("Iterable", value)
            || self.type_matches_value("Callable", value)
        {
            return Ok(value.clone());
        }
        let mut answer = Value::NIL;
        for reader in readers {
            answer = self.call_reader(value, reader)?;
            if matches!(answer.view(), ValueView::Num(n) if n.is_infinite()) {
                return Ok(answer);
            }
        }
        // A `Real` of the program is an object itself.
        if is_object(&answer) {
            let whole = matches!(readers.last(), Some(&"Int" | &"UInt"));
            answer = self.call_reader(&answer, if whole { "Int" } else { "Bridge" })?;
        }
        Ok(crate::value::numeric_payload::numeric_subclass_payload(&answer).unwrap_or(answer))
    }

    /// Call the coercion method `reader` of `value` from inside a built-in.
    // Cost: that of the method.
    pub(crate) fn call_reader(&mut self, value: &Value, reader: &str) -> Result<Value, RuntimeError> {
        let caller_code = self.current_code;
        // The arguments of the built-in are not the method's.
        let sources = self.dispatch.take_pending_call_arg_sources();
        let answer = self.try_compiled_method_or_interpret(value.clone(), reader, Vec::new());
        self.dispatch.set_pending_call_arg_sources(sources);
        self.reconcile_caller_after_internal_dispatch(caller_code);
        answer
    }

    /// The start and the length given to `substr-rw`, read as `substr` reads
    /// its own.
    // Cost: O(1), plus the length of a string argument and the methods called
    // on an object.
    pub(super) fn substr_rw_positions(
        &mut self,
        target: &Value,
        args: Vec<Value>,
    ) -> Result<Vec<Value>, RuntimeError> {
        let read = self.method_counts(target, crate::sym!("substr"), &args)?;
        Ok(read.unwrap_or(args))
    }

    /// An `Iterable` object used as a subscript is the slice of what it
    /// iterates, unless a `$` keeps it: then it is one index or key. Any other
    /// subscript passes unchanged, and so does every one in a program whose own
    /// `postcircumfix` candidates may want the object.
    // Cost: O(1) unless `index` is such an object, then O(n), n = its elements.
    pub(crate) fn iterable_object_slice(&mut self, index: Value) -> Result<Value, RuntimeError> {
        if !index.is_iterable_instance()
            || index.instance_is_itemized()
            || [true, false].into_iter().any(|positional| {
                self.user_subscript_candidate_possible(
                    crate::lexical_builtin_op::postcircumfix_of_subscript(positional),
                    positional,
                )
            })
        {
            return Ok(index);
        }
        self.elements_of_object(index)
    }

    /// A `[ ]` subscript with each object, alone or in a slice, read as its
    /// `Int`; an `Iterable` one that no `$` keeps is the slice of what it
    /// iterates.
    // Cost: O(n), n = elements of a list subscript, plus the methods called;
    // else O(1).
    pub(crate) fn object_subscript(&mut self, index: Value) -> Result<Value, RuntimeError> {
        match index.view() {
            ValueView::Array(items, kind) => {
                if kind.is_itemized() || !holds_object(&items) {
                    return Ok(index);
                }
                let read: Result<Vec<Value>, RuntimeError> = items
                    .iter()
                    .map(|item| {
                        let kept = item.is_container_ref() || item.instance_is_itemized();
                        let item = item.deref_container();
                        let item = if kept {
                            item
                        } else {
                            self.elements_of_object(item)?
                        };
                        self.object_subscript(item)
                    })
                    .collect();
                Ok(Value::array(read?))
            }
            ValueView::Seq(items) if holds_object(&items) => {
                self.object_subscript(Value::array(items.to_vec()))
            }
            ValueView::Instance { .. } | ValueView::Mixin(..) if is_object(&index) => {
                if !self.type_matches_value("Iterable", &index) {
                    return self.number_of_object(&index, &["Int"]);
                }
                let sliced = index.is_iterable_instance() && !index.instance_is_itemized();
                let has_int = match index.view() {
                    ValueView::Instance { class_name, .. } => {
                        self.has_user_method_memo(class_name, crate::sym!("Int"))
                    }
                    _ => false,
                };
                if !sliced && (has_int || self.type_matches_value("Cool", &index)) {
                    return self.call_reader(&index, "Int");
                }
                let elements = self.elements_of_object(index)?;
                if is_object(&elements) {
                    return Ok(elements);
                }
                self.object_subscript(elements)
            }
            _ => Ok(index),
        }
    }

    /// The list that an `Iterable` object, or one of a class made from `List`
    /// or `Array`, iterates; any other value as it is.
    // Cost: O(n), n = its elements.
    fn elements_of_object(&mut self, value: Value) -> Result<Value, RuntimeError> {
        if let ValueView::Instance { attributes, .. } = value.view()
            && let Some(elements) = attributes.as_map().get(crate::symbol::wk::array_storage())
        {
            return Ok(Value::array(crate::runtime::utils::value_to_list(elements)));
        }
        self.iterable_instance_elements(value)
    }
}
