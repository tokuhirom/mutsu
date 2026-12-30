//! `Match`'s rows (ADR-11276 §9.18).
//!
//! A regex match is a lazy value (`ValueRepr::Match`: a capture node and the
//! shared subject) until something asks for its structure. The scalar
//! accessors (`from`, `to`, `pos`, `Str`, `Bool`, `orig`, `made`, ...) answer
//! straight from the node through the seam accessors of `value::match_view`,
//! so a call to one of them does not materialize the match; the structural
//! ones (`gist`, `raku`, `caps`, `chunks`, `actions`) read the attribute map
//! and so do (that is the same cost the cascade paid). A handler therefore
//! never reads its receiver through `view()` unless it needs the map.
//!
//! Only a plain `Match` has the shape: a grammar cursor reports the grammar's
//! own class and may override any of these, and an instance of a `Match`
//! subclass has another class name. The cascade's `Match` blocks keep
//! answering those receivers, calling these handlers.

use super::{Handler, MethodRow, RowFlags};
use crate::builtins::methods_0arg::match_helpers;
use crate::value::{AttrMap, RuntimeError, Value, ValueView};

macro_rules! row {
    ($name:literal, $handler:ident) => {
        MethodRow {
            owner: "Match",
            name: $name,
            arity: 0,
            handler: Handler::Pure($handler),
            flags: RowFlags::NONE,
            named: &[],
        }
    };
}

pub(super) static ROWS: &[MethodRow] = &[
    row!("from", from_row),
    row!("to", to_row),
    row!("pos", pos_row),
    row!("Str", str_row),
    row!("Bool", bool_row),
    row!("orig", orig_row),
    row!("target", target_row),
    row!("made", made_row),
    row!("ast", made_row),
    row!("clone", clone_row),
    row!("prematch", prematch_row),
    row!("postmatch", postmatch_row),
    row!("actions", actions_row),
    row!("caps", caps_row),
    row!("chunks", chunks_row),
    // A subclass instance reaches it through [`late_answer`].
    MethodRow {
        owner: "Match",
        name: "gist",
        arity: 0,
        handler: Handler::Interp(gist_row),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "Match",
        name: "gist",
        arity: 1,
        handler: Handler::Interp(gist_row),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    MethodRow {
        owner: "Match",
        name: "raku",
        arity: 0,
        handler: Handler::Interp(raku_row),
        flags: RowFlags::NONE,
        named: &[],
    },
    // The numeric and text views of the matched text: what `Cool` gives any
    // value, applied to `Match.Str`, so the answers are the string's own
    // (`"42".Int`, a `Failure` for `"b".Int`).
    row!("Int", int_row),
    row!("Num", num_row),
    row!("Numeric", numeric_row),
    row!("chars", chars_row),
    row!("not", not_row),
    row!("WHICH", which_row),
    MethodRow {
        owner: "Match",
        name: "replace-with",
        arity: 1,
        handler: Handler::Narrow(replace_with_row),
        flags: RowFlags::ANY_ARGS,
        named: &[],
    },
    // `make` writes the match's `.made` and the interpreter's `$/.made`
    // (§9.164). A grammar cursor and a `Match` subclass instance reach it
    // through [`late_answer`].
    MethodRow {
        owner: "Match",
        name: "make",
        arity: 1,
        handler: Handler::Interp(make_row),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::OBJECT_ARGS),
        named: &[],
    },
    // The NQP cursor protocol (#7883, #7931; ADR-11276 §9.227). A leading
    // `!` is an ordinary identifier character in NQP, not Raku's
    // private-method marker: rakudo answers `Match.^lookup("!cursor_init")`
    // like any other method. `!cursor_init` builds a cursor over its target
    // (`Match.!cursor_init($s, :c(0))`), on the type object the cursor gets.
    MethodRow {
        owner: "Match",
        name: "!cursor_init",
        arity: 1,
        handler: Handler::Interp(cursor_init_row),
        flags: RowFlags::OWNER_ONLY
            .or(RowFlags::TYPE_OBJECT_OK)
            .or(RowFlags::ANY_ARGS)
            .or(RowFlags::OBJECT_ARGS),
        named: &["c", "p"],
    },
    // `!reduce` runs the live parse's action of the given name on a cursor
    // (a grammar `method` that matched by hand, as Alma's operator rules do).
    MethodRow {
        owner: "Match",
        name: "!reduce",
        arity: 1,
        handler: Handler::Interp(cursor_reduce_row),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::ANY_ARGS),
        named: &[],
    },
    // `CURSOR_MORE` advances a cursor to the next match of the regex that
    // produced it.
    MethodRow {
        owner: "Match",
        name: "CURSOR_MORE",
        arity: 0,
        handler: Handler::Interp(cursor_more_row),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    // `Cursor.MATCH` is the Match of a cursor; mutsu's cursor already is one
    // (Grammar::Tracer::Compact calls `$result.MATCH`).
    MethodRow {
        owner: "Match",
        name: "MATCH",
        arity: 0,
        handler: Handler::Interp(match_row),
        flags: RowFlags::OWNER_ONLY,
        named: &[],
    },
    // `Match.CURSOR` is the receiver itself (rakudo: `method CURSOR() { self }`),
    // a holdover from when Cursor and Match were separate types
    // (JSON::Pointer's `self.CURSOR.pos` in a grammar method).
    MethodRow {
        owner: "Match",
        name: "CURSOR",
        arity: 0,
        handler: Handler::Interp(cursor_row),
        flags: RowFlags::OWNER_ONLY.or(RowFlags::TYPE_OBJECT_OK),
        named: &[],
    },
];

/// The answer of one of `Match`'s late rows (`gist`, `make`, the cursor protocol)
/// for a receiver of the `Match` family: a match of any kind (a plain match,
/// a grammar cursor, an instance of a `Match` subclass) or the type object
/// of `Match` or of a grammar. `None` for any other call, and for a method
/// `Match` declares no late row of, which the cascades answer.
// Cost: O(1) to find the row, plus O(m) for a receiver that is not a match,
// m = classes in its MRO, plus the handler's own cost.
pub(crate) fn late_answer(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    method: crate::symbol::Symbol,
    args: &[Value],
) -> Option<Result<Value, RuntimeError>> {
    if !crate::builtins::method_table::owner_declares_late(crate::sym!("Match"), method) {
        return None;
    }
    let of_match_family = target.is_match_instance()
        || match target.view() {
            ValueView::Package(name)
            | ValueView::Instance {
                class_name: name, ..
            } => {
                name == crate::sym!("Match")
                    || interp
                        .types
                        .class_mro(name.as_str())
                        .contains(&crate::sym!("Match"))
            }
            _ => false,
        };
    if !of_match_family {
        return None;
    }
    // `grammar G { method gist { ... } }` answers for itself.
    if method == crate::sym!("gist")
        && let ValueView::Instance { class_name, .. } = target.view()
        && interp.has_user_method_memo(class_name, method)
    {
        return None;
    }
    crate::builtins::method_table::invoke_mro_late(
        interp,
        &["Match"],
        method.as_str(),
        args,
        target,
    )
}

/// `Match.!cursor_init($target, :c($pos))` / `:p($pos)`: a fresh cursor over
/// `$target`, of the receiver's class.
// Cost: O(m) for a grammar receiver, m = classes in its MRO, plus O(n) to copy
// the n-char target.
fn cursor_init_row(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    args: &[Value],
    named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    interp.cursor_init(target, &args[0], named.get("c"), named.get("p"))
}

/// `$cursor.CURSOR_MORE`: the next match of the regex that produced the
/// cursor, as a new cursor.
// Cost: O(n), n = chars of the subject, to match the regex again.
fn cursor_more_row(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    _args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    target
        .is_match_instance()
        .then(|| interp.cursor_more(target))
}

/// `$cursor."!reduce"($name)`: the cursor, after the actions' `$name` ran
/// on it.
// Cost: O(m) to find the action, plus its body (see `cursor_reduce`).
fn cursor_reduce_row(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !target.is_match_instance() {
        return None;
    }
    let name = args.first()?.to_string_value();
    Some(interp.cursor_reduce(target, &name))
}

/// `$cursor.MATCH`: the cursor itself, which already is a `Match`.
// Cost: O(1).
fn match_row(
    _interp: &mut crate::runtime::Interpreter,
    target: &Value,
    _args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    target.is_match_instance().then(|| Ok(target.clone()))
}

/// `$cursor.CURSOR`: the receiver itself, whatever kind of `Match`-family
/// value it is (a match, a grammar cursor, a grammar instance a `method`
/// rule runs on, a type object); [`late_answer`] has checked the family.
// Cost: O(1).
fn cursor_row(
    _interp: &mut crate::runtime::Interpreter,
    target: &Value,
    _args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    Some(Ok(target.clone()))
}

/// `Match.make($value)`: the value, now the match's `.made`.
// Cost: O(1).
fn make_row(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    interp.match_make(target, &args[0]).map(Ok)
}

/// `Match.from`: the offset the match starts at, in graphemes.
// Cost: O(1) for an ASCII subject; O(p) otherwise, p = chars before the match.
pub(crate) fn from(target: &Value) -> Value {
    Value::int(match_helpers::match_value_from(target))
}

/// `Match.to`: the offset the match ends at, in graphemes.
// Cost: O(1) for an ASCII subject; O(p) otherwise, p = chars before the end.
pub(crate) fn to(target: &Value) -> Value {
    Value::int(match_helpers::match_value_to(target))
}

/// `Match.pos`: where the match left the cursor, in graphemes.
// Cost: O(1) for an ASCII subject; O(p) otherwise, p = chars before it.
pub(crate) fn pos(target: &Value) -> Value {
    Value::int(match_helpers::match_visible_pos(
        target,
        target.match_pos().unwrap_or(0),
    ))
}

/// `Match.Str`: the matched text.
// Cost: O(k), k = chars matched (copied out of the shared subject).
pub(crate) fn str_value(target: &Value) -> Value {
    target
        .match_str_value()
        .unwrap_or_else(|| Value::str(String::new()))
}

/// `Match.Bool`: a failed `.subparse` match is false; every other match is
/// true, an empty one included.
// Cost: O(1).
pub(crate) fn truthiness(target: &Value) -> Value {
    Value::truth(!target.match_is_failed())
}

/// `Match.orig` (and `target`): the string the match ran against.
// Cost: O(1) (the shared subject).
pub(crate) fn orig(target: &Value) -> Value {
    target
        .match_orig()
        .unwrap_or_else(|| Value::str(String::new()))
}

/// `Match.made` (and `ast`): the made value, `Nil` when there is none.
// Cost: O(1).
pub(crate) fn made(target: &Value) -> Value {
    target.match_ast().unwrap_or(Value::NIL)
}

/// `Match.prematch`: the text before the match.
// Cost: O(p), p = chars of the prefix, for a lazy match (sliced from its shared
// subject); O(n), n = chars of `.orig`, for a rebuilt eager one.
pub(crate) fn prematch(target: &Value) -> Value {
    if let Some(pre) = target.match_side_text(true) {
        return Value::str(pre);
    }
    if let Some(orig) = target.match_subject_text() {
        let from = target.match_from().unwrap_or(0).max(0) as usize;
        let chars: Vec<char> = orig.chars().collect();
        return Value::str(chars[..from.min(chars.len())].iter().collect::<String>());
    }
    Value::str(String::new())
}

/// `Match.postmatch`: the text after the match.
// Cost: O(s), s = chars of the suffix, for a lazy match (sliced from its shared
// subject); O(n), n = chars of `.orig`, for a rebuilt eager one.
pub(crate) fn postmatch(target: &Value) -> Value {
    if let Some(post) = target.match_side_text(false) {
        return Value::str(post);
    }
    if let Some(orig) = target.match_subject_text() {
        let to = target.match_to().unwrap_or(0).max(0) as usize;
        let chars: Vec<char> = orig.chars().collect();
        return Value::str(chars[to.min(chars.len())..].iter().collect::<String>());
    }
    Value::str(String::new())
}

/// `Match.actions`: the actions object a grammar parse ran with, `Nil` when
/// there is none.
// Cost: O(a), a = attributes of the match.
pub(crate) fn actions(attributes: &AttrMap) -> Value {
    attributes.get("actions").cloned().unwrap_or(Value::NIL)
}

/// `Match.caps`: the captures in order, as `Pair`s.
// Cost: O(c log c), c = captures (sorted by position).
pub(crate) fn caps(attributes: &AttrMap) -> Value {
    match_helpers::match_caps(attributes)
}

/// `Match.chunks`: the matched and unmatched stretches in order.
// Cost: O(c log c + n), c = captures, n = chars of the match.
pub(crate) fn chunks(attributes: &AttrMap) -> Value {
    match_helpers::match_chunks(attributes)
}

/// `Match.gist`: the text of the match in corner brackets, then the positional
/// and named captures nested. The text of a match whose class has its own
/// `Str` (`grammar G { method Str { ... } }`) is that method's.
// Cost: O(c + n), c = captures (recursively), n = chars of the match, plus the
// user's `Str` for each.
fn gist_row(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if !target.is_match_instance() {
        return None;
    }
    // `.gist($depth)` is the gist of a match that is a capture of another one.
    let depth = match args.first() {
        None => 0.0,
        Some(depth) => crate::runtime::to_float_value(depth)?,
    };
    let mut died = None;
    let mut own_text = |matched: &Value| {
        let ValueView::Instance { class_name, .. } = matched.view() else {
            return None;
        };
        if died.is_some() || !interp.has_user_method_memo(class_name, crate::sym!("Str")) {
            return None;
        }
        match interp.call_method_with_values(matched.clone(), "Str", Vec::new()) {
            Ok(text) => Some(text.to_string_value()),
            Err(err) => {
                died = Some(err);
                None
            }
        }
    };
    // Below -1 there is no indentation left to take away.
    let level = depth.clamp(-1.0, 10_000.0) as i64;
    let text = crate::runtime::utils::match_gist_with(target, level.max(0) as usize, &mut own_text);
    let text = if depth == 0.0 {
        text
    } else {
        format!("=> {text}\n")
    };
    Some(died.map_or(Ok(Value::str(text)), Err))
}

/// `Match.raku`: the `Match.new(...)` constructor call that rebuilds it.
// Cost: O(c + n), c = captures (recursively), n = chars of the match.
pub(crate) fn raku(attributes: &AttrMap) -> Value {
    Value::str(match_helpers::match_raku_repr(attributes))
}

/// [`raku`], which shows what `make` left: a `.map` in it runs first.
// Cost: as `raku`, plus the callbacks of what was made.
fn raku_row(
    interp: &mut crate::runtime::Interpreter,
    target: &Value,
    _args: &[Value],
    _named: crate::builtins::method_table::Named<'_>,
) -> Option<Result<Value, RuntimeError>> {
    if let Err(error) = interp.reify_made_of_match(target) {
        return Some(Err(error));
    }
    match target.view() {
        ValueView::Instance { attributes, .. } => Some(Ok(raku(&attributes.as_map()))),
        _ => None,
    }
}

fn from_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(from(target))
}

fn to_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(to(target))
}

fn pos_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(pos(target))
}

fn str_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(str_value(target))
}

fn bool_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(truthiness(target))
}

fn orig_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(orig(target))
}

/// `Match.target`: the text matched, also where `.orig` is another value.
// Cost: O(1) for a `Str`; otherwise the value's text.
fn target_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    let orig = orig(target);
    if orig.is_str_value() {
        return Ok(orig);
    }
    Ok(Value::str(match target.match_subject_text() {
        Some(text) => text.to_string(),
        None => orig.to_string_value(),
    }))
}

fn made_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(made(target))
}

/// `Match.clone`: a match is immutable, so a value clone (sharing the
/// attribute storage) is a correct clone that keeps every capture.
// Cost: O(1).
fn clone_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(target.clone())
}

fn prematch_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(prematch(target))
}

fn postmatch_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(postmatch(target))
}

/// A row whose handler reads the attribute map, which materializes a lazy
/// match.
macro_rules! attr_row_fns {
    ($($row:ident => $handler:ident),* $(,)?) => {
        $(
            fn $row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
                match target.view() {
                    ValueView::Instance { attributes, .. } => Ok($handler(&attributes.as_map())),
                    _ => Err(RuntimeError::new(concat!(
                        "Match.",
                        stringify!($handler),
                        ": receiver is not a Match"
                    ))),
                }
            }
        )*
    };
}

attr_row_fns! {
    actions_row => actions,
    caps_row => caps,
    chunks_row => chunks,
}

/// A zero-argument method of the matched text, answered by the string's own.
// Cost: O(k) plus the string's method, k = chars matched.
fn of_matched_text(target: &Value, method: &str) -> Result<Value, RuntimeError> {
    let text = str_value(target);
    crate::builtins::native_method_0arg(&text, crate::symbol::Symbol::intern(method))
        .unwrap_or_else(|| {
            Err(RuntimeError::new(format!(
                "No such method '{method}' for invocant of type 'Match'"
            )))
        })
}

/// `Match.Int`: the matched text as an `Int`.
// Cost: O(k), k = chars matched.
fn int_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    of_matched_text(target, "Int")
}

/// `Match.Num`: the matched text as a `Num`.
// Cost: O(k), k = chars matched.
fn num_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    of_matched_text(target, "Num")
}

/// `Match.Numeric`: the matched text as a number.
// Cost: O(k), k = chars matched.
fn numeric_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    of_matched_text(target, "Numeric")
}

/// `Match.chars`: the length of the matched text, in graphemes.
// Cost: O(k), k = chars matched.
fn chars_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    of_matched_text(target, "chars")
}

/// `Match.not`: whether the match failed.
// Cost: O(1).
fn not_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(Value::truth(!truthiness(target).truthy()))
}

/// `Match.WHICH`: the identity of the match object.
// Cost: O(1).
fn which_row(target: &Value, _args: &[Value]) -> Result<Value, RuntimeError> {
    Ok(crate::builtins::methods_0arg::which::which_of(target))
}

/// `Match.replace-with($replacement)`: the subject with the matched part
/// replaced, `Nil` for a failed match.
// Cost: O(n + r), n = subject chars copied and r = replacement chars.
pub(crate) fn replace_with(target: &Value, replacement: &Value) -> Option<Value> {
    if target.match_is_failed() {
        return Some(Value::NIL);
    }
    let before = target.match_side_text(true).or_else(|| {
        let orig = target.match_subject_text()?;
        let from = target.match_from()?.max(0) as usize;
        Some(orig.chars().take(from).collect())
    })?;
    let after = target.match_side_text(false).or_else(|| {
        let orig = target.match_subject_text()?;
        let to = target.match_to()?.max(0) as usize;
        Some(orig.chars().skip(to).collect())
    })?;
    Some(Value::str(format!(
        "{}{}{}",
        before,
        replacement.to_string_value(),
        after
    )))
}

fn replace_with_row(target: &Value, args: &[Value]) -> Option<Result<Value, RuntimeError>> {
    let [replacement] = args else {
        return None;
    };
    replace_with(target, replacement).map(Ok)
}
