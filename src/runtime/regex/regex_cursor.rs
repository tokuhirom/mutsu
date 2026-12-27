//! The NQP cursor protocol, as far as mutsu exposes it to user code (#7883).
//!
//! Rakudo's regex engine drives a regex by hand through a *cursor*: a `Match`
//! that has not finished matching yet. Ecosystem code reaches for the same
//! protocol to match at a known position and read the resulting cursor's
//! `$!from` / `$!pos` instead of going through `~~` and a `Match` object
//! (`String::Utils`'s `replace`/`replace-all` are written entirely in it):
//!
//! ```raku
//! my $cursor-init = Match.^lookup("!cursor_init");
//! my $cursor := /foo/($cursor-init(Match, "xfoox", :0c));
//! say $cursor.pos;   # 4
//! ```
//!
//! Four pieces make that work, and this module owns all four:
//!
//! 1. `Match.^lookup("!cursor_init")` must find a method whose name begins
//!    with `!`. Those are not Raku private methods — in NQP a leading `!` is
//!    an ordinary part of the identifier, and rakudo lists `!cursor_init`
//!    among `Match.^methods` — so they are exposed here as a small named set
//!    rather than through the `is_private` machinery.
//! 2. `!cursor_init` itself, which builds the cursor.
//! 3. Invoking a `Regex` (or a grammar token method) **on a cursor**, which
//!    means "match at this cursor and report where you got to".
//! 4. `CURSOR_MORE`, which advances a cursor that just matched to the next
//!    match of the *same* regex — the `while` half of the idiom
//!    (`String::Utils`'s `replace-all`, #7931).
//!
//! ## Cursor shape
//!
//! A cursor is a `Match`, not a separate type — verified against rakudo:
//! `Match.^lookup("!cursor_init")(Match, "xfoox", :0c).^name` is `Match`. So
//! mutsu reuses its own `Match` representation, with rakudo's two NQP-level
//! attributes mapped onto it:
//!
//! | rakudo | mutsu `Match` attribute |
//! | --- | --- |
//! | `$!orig` | `orig` |
//! | `$!from` | `from` |
//! | `$!pos`  | `to` (`.pos` already reads `to`) |
//!
//! `$!from == -1` is rakudo's own "this cursor has not started matching"
//! marker, and it is what selects scanning over anchoring — measured against
//! rakudo 2026.07:
//!
//! | init | `$!from` | `$!pos` | `/foo/` on `"xfoox"` |
//! | --- | --- | --- | --- |
//! | `:c(0)` | -1 | 0 | from=1 pos=4 (scanned) |
//! | `:p(0)` | 0 | 0 | from=0 pos=-3 (anchored, failed) |
//! | `:p(1)` | 1 | 1 | from=1 pos=4 (anchored, matched) |
//!
//! A failed cursor is a *failed* `Match` (`.defined` is `True`, `.Bool` is
//! `False`, gists as `#<failed match>`) whose `$!from` is the position the
//! attempt started at and whose `$!pos` is [`CURSOR_FAIL_POS`].
//!
//! ## `CURSOR_MORE`
//!
//! rakudo's `Cursor.CURSOR_MORE` re-invokes the cursor's own `$!regexsub` on a
//! fresh un-started cursor placed just past the last match, so a caller can
//! walk every match without re-scanning the prefix:
//!
//! ```raku
//! my $global = Match.^lookup("CURSOR_MORE");
//! my $c := /o/($cursor-init(Match, "foo boo", :0c));
//! $c := $global($c) while $c.pos >= 0;   # [1,2] [2,3] [5,6] [6,7] [7,-3]
//! ```
//!
//! Two details of it were measured against rakudo 2026.07 and are load-bearing:
//!
//! - the resumption position is `$!pos`, bumped by one when the last match was
//!   **zero-width** (`$!from == $!pos`) — otherwise `/x*/` would find the same
//!   empty match forever;
//! - the fresh cursor is un-started (`$!from == -1`), so the re-invocation
//!   *scans* forward rather than anchoring, and a run that finds nothing more
//!   yields the ordinary failed cursor (`$!pos == -3`).
//!
//! mutsu therefore has to remember which callable produced a cursor. That is
//! [`crate::value::match_view::CURSOR_REGEXSUB_ATTR`], stamped on the result of
//! every cursor-protocol regex call and re-invoked through the same
//! `Regex.CALL-ME` path the original call took — so an `rx:i//`'s adverbs, or
//! any later fix to how they are honoured, are inherited rather than
//! reconstructed from a pattern string.
//!
//! ## What this does NOT adopt
//!
//! Only the entry points the idiom needs. The rest of the protocol
//! (`!cursor_start`, `!cursor_pass`, `!cursor_capture`, the `$!shared` /
//! `$!braid` state NQP threads through a parse) stays internal to mutsu's own
//! engine: a cursor here is produced complete, never advanced step by step by
//! user code. One consequence is that a cursor mutsu returns carries its
//! captures, where rakudo's carries none until `!reduce` builds the Match —
//! strictly more information, and not something the idiom reads.
//!
//! `CURSOR_MORE` resumes a cursor produced by **a `Regex` called on a cursor**,
//! and only that. Two narrower surfaces are deliberately left out:
//!
//! - an ordinary `"abc".match(/b/)`. In rakudo every `Match` *is* a spent
//!   `Cursor` and carries its `$!regexsub`, so `CURSOR_MORE` works on one;
//!   here the stamp would have to go on every match the engine produces, and
//!   since it rebuilds the Match eagerly that would cost ADR-0016 P5's
//!   laziness on the hottest path in the interpreter for a surface no known
//!   consumer reaches for. Making it free instead means threading the invoked
//!   regex down to the engine entry points — the same objection the
//!   `cursor_class` stamp records, and a change worth its own issue if a
//!   consumer ever needs it.
//! - a grammar *token method* called on a cursor. Its result feeds the
//!   custom-HOW subrule side channel by instance identity
//!   (`regex_token_method`), so stamping the regexsub on it would perturb a
//!   path that has nothing to do with this protocol.
//!
//! `CURSOR_MORE` on either reports that rather than guessing — as it does for
//! a cursor that never ran, or one whose match failed (rakudo dies with a null
//! `$!regexsub` on both of those too).
//!
//! Finally, `.^lookup`'s *return value* is still a plain mutsu `Method`:
//! rakudo answers an `NQPRoutine` for `!cursor_init` and a
//! `Method+{is-implementation-detail}` for `CURSOR_MORE`. Both are callable
//! and that is all the idiom uses; mutsu has no NQP-level routine type to
//! report.

use super::super::*;
use crate::core_ext::RegexCapturesRegexSpanFinishExt;

/// `$!pos` of a cursor whose match failed. rakudo reports -3 (an NQP
/// backtracking-state marker, not merely "negative"), and consumers test
/// `$pos >= 0`, so any negative value works — this one matches the oracle.
pub(crate) const CURSOR_FAIL_POS: i64 = -3;

/// `$!from` of a cursor that has not started matching (`:c`). Selects
/// scanning; a `:p` cursor carries its anchor position here instead.
pub(crate) const CURSOR_NOT_STARTED: i64 = -1;

impl Interpreter {
    /// `Type.!cursor_init($target, :c($pos))` / `:p($pos)` — build a fresh
    /// cursor over `$target`.
    // Cost: O(m), m = classes in the receiver's MRO, plus O(n) to copy the
    // n-char target.
    pub(crate) fn cursor_init(
        &mut self,
        target: &Value,
        orig: &Value,
        c: Option<&Value>,
        p: Option<&Value>,
    ) -> Option<Result<Value, RuntimeError>> {
        // The receiver is the type object the cursor should have: `Match` for
        // a plain regex, the grammar's own type for a parse (rakudo: a
        // grammar's cursors are Match objects of the grammar's own type).
        let cursor_class = match target.view() {
            ValueView::Package(name) => name.resolve(),
            ValueView::Instance { class_name, .. } => class_name.resolve(),
            _ => "Match".to_string(),
        };
        if cursor_class != "Match"
            && !self
                .types.class_mro(&cursor_class)
                .iter()
                .any(|c| *c == crate::sym!("Match"))
        {
            return None;
        }
        let orig = orig.unwrap_varref().to_string_value();
        // `:c` -- continue/scan from here: the cursor has not started, so
        // calling a regex on it searches forward. `:p` -- anchored at here:
        // the cursor is already at its start, so calling a regex on it
        // matches exactly there.
        let (from, pos) = match (p, c) {
            (Some(p), _) => {
                let pos = p.to_f64() as i64;
                (pos, pos)
            }
            (None, Some(c)) => (CURSOR_NOT_STARTED, c.to_f64() as i64),
            (None, None) => (CURSOR_NOT_STARTED, 0),
        };
        Some(Ok(make_cursor_value(
            &cursor_class,
            &orig,
            from,
            pos,
            false,
        )))
    }





    /// `$regex($cursor)` — run a `Regex` value against the cursor and return
    /// the resulting cursor. `None` when the argument is not a cursor, so an
    /// ordinary (unsupported) `Regex.CALL-ME` still reports itself as such.
    pub(crate) fn try_call_regex_on_cursor(
        &mut self,
        regex: &Value,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let pattern = match regex.view() {
            ValueView::Regex(p) => p.to_string(),
            ValueView::RegexWithAdverbs(a) => a.pattern.to_string(),
            _ => return None,
        };
        let cursor = args.first()?;
        // A grammar `method`'s own `self` is a cursor too (`/x/(self)`):
        // the in-progress instance carrying `orig`/`pos`.
        let (orig, start, anchored) = cursor_call_position(cursor)
            .or_else(|| subrule_invocant_position(cursor))?;
        let cursor_class = cursor_class_of(cursor);
        let next = self.run_regex_at_cursor(&pattern, &orig, start, anchored, &cursor_class);
        // Remember what produced this cursor, so `CURSOR_MORE` can resume it.
        Some(Ok(stamp_cursor_regexsub(next, regex)))
    }

    /// `r($cursor, |args)` for a declared `regex r`: matched at the cursor, as
    /// a call of the `Regex` itself is. An argument that is no cursor is an
    /// error, as is a wrong number of them. `None` when no regex has the name.
    /// `G::r(...)` calls the `our regex r` of `G`; any other rule of `G` is a
    /// method of it, which that name does not reach (#24889).
    // Cost: O(d) to find the d candidates, then the match.
    pub(crate) fn call_declared_regex(
        &mut self,
        name: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        let qualified = crate::qualified::is_qualified_str(name);
        let defs = if qualified {
            self.our_token_defs(name)?
        } else {
            self.resolve_token_defs(name)?
        };
        let is_cursor = args.first().is_some_and(|cursor| {
            cursor_call_position(cursor).is_some() || subrule_invocant_position(cursor).is_some()
        });
        if is_cursor {
            if qualified {
                let regex = self.resolve_code_var(name);
                return self.try_call_regex_on_cursor(&regex, args);
            }
            let pattern = match self.eval_token_call_values(name, &args[1..], false) {
                Ok(pattern) => pattern?,
                Err(err) => return Some(Err(err)),
            };
            return self.try_call_regex_on_cursor(&Value::regex(pattern), args);
        }
        let (required, most) = regex_parameter_counts(&defs);
        Some(Err(
            crate::runtime::refused_argument::regex_with_parameters_called_directly(
                args, required, most,
            ),
        ))
    }

    /// `$cursor."!reduce"($name)` -- the NQP cursor protocol's reduction: the
    /// live parse's actions run their `$name` method on the cursor (as
    /// `$actions.$name($cursor)`), so a grammar `method` that matched by hand
    /// fires the action a token would have. The cursor comes back, its
    /// `.made` set by the action's `make`. Outside an action-driven parse, or
    /// when the actions have no such method, nothing runs.
    // Cost: O(m) to find the action, m = MRO depth of the actions class,
    // plus the action's own body.
    pub(crate) fn cursor_reduce(
        &mut self,
        cursor: &Value,
        name: &str,
    ) -> Result<Value, RuntimeError> {
        if let Some(actions) = self.regex_state.current_grammar_actions.clone() {
            let (_, result) = self.call_grammar_action_method(&actions, name, None, cursor);
            match result {
                Err(error) if error.is_method_not_found_for(name) => {}
                other => {
                    other?;
                }
            }
        }
        Ok(cursor.clone())
    }



    /// `$cursor.CURSOR_MORE` — the next match of the regex that produced
    /// `cursor`, as a new cursor. See the module doc for the two measured
    /// details (the zero-width bump, and resuming un-started so the
    /// re-invocation scans).
    // Cost: O(n), n = chars of the subject, to match the regex again.
    pub(crate) fn cursor_more(&mut self, cursor: &Value) -> Result<Value, RuntimeError> {
        let Some(regexsub) = cursor.match_cursor_regexsub() else {
            return Err(RuntimeError::new(
                "CURSOR_MORE: no regex to resume (only a cursor a Regex was called on can be advanced)",
            ));
        };
        let from = cursor.match_from().unwrap_or(CURSOR_NOT_STARTED);
        let pos = cursor.match_to().unwrap_or(CURSOR_FAIL_POS);
        if pos < 0 {
            return Err(RuntimeError::new(
                "CURSOR_MORE: cannot advance a cursor whose match failed",
            ));
        }
        let orig = cursor
            .match_orig()
            .map(|v| v.to_string_value())
            .unwrap_or_default();
        // A zero-width match would otherwise be found again in the same
        // place, forever; rakudo bumps past it by one.
        let next = if from == pos { pos + 1 } else { pos };
        let cursor_class = cursor_class_of(cursor);
        let fresh = make_cursor_value(&cursor_class, &orig, CURSOR_NOT_STARTED, next, false);
        // Through `CALL-ME`, i.e. the same path `$regex($cursor)` takes, so
        // the resumed call and the original one cannot drift apart.
        self.call_method_with_values(regexsub, "CALL-ME", vec![fresh])
    }

    /// Shared body of a cursor call: match `pattern` against `orig` at (or
    /// from) `start`, and wrap the outcome as a cursor.
    pub(crate) fn run_regex_at_cursor(
        &mut self,
        pattern: &str,
        orig: &str,
        start: usize,
        anchored: bool,
        cursor_class: &str,
    ) -> Value {
        let caps = if anchored {
            self.regex_match_with_captures_at(pattern, orig, start)
        } else {
            self.regex_match_with_captures_from(pattern, orig, start)
        };
        match caps {
            Some(caps) => {
                let target = caps
                    .target()
                    .cloned()
                    .unwrap_or_else(|| MatchTarget::new(orig));
                Value::make_match_object_full(
                    caps.from as i64,
                    caps.to as i64,
                    &caps.positional,
                    &caps.named,
                    target,
                )
                .with_match_cursor_pos(caps.narrowed_pos())
            }
            None => cursor_failure(cursor_class, orig, start),
        }
    }

}

/// Build a cursor `Match` value directly from its NQP-level attributes.
/// `failed` marks it as a failed match (`.Bool` is `False`), which is what
/// a cursor whose regex did not match is.
///
/// `pub(crate)`: also used by `methods_grammar_method_start` to build the
/// `self` a grammar's method-shaped start rule (`method TOP { ... }`,
/// issue #8752) runs with, so a delegating call back into the grammar
/// (`self.some-rule`) continues from real parse state.
pub(crate) fn make_cursor_value(
    cursor_class: &str,
    orig: &str,
    from: i64,
    pos: i64,
    failed: bool,
) -> Value {
    make_cursor_value_of(cursor_class, Value::str(orig.to_string()), from, pos, failed)
}

/// [`make_cursor_value`] over `orig`, a `Str` the cursor shares (no
/// copy of the subject).
// Cost: O(1) plus the instance's attribute map.
pub(crate) fn make_cursor_value_of(
    cursor_class: &str,
    orig: Value,
    from: i64,
    pos: i64,
    failed: bool,
) -> Value {
    let mut attrs = HashMap::new();
    attrs.insert("str".to_string(), Value::str_from(""));
    attrs.insert("from".to_string(), Value::int(from));
    attrs.insert("to".to_string(), Value::int(pos));
    // `make_failed_match_value` keeps a redundant `pos` alongside `to`;
    // mirror that shape so every eager Match instance looks the same.
    attrs.insert("pos".to_string(), Value::int(pos));
    attrs.insert("orig".to_string(), orig);
    attrs.insert("list".to_string(), Value::array(Vec::new()));
    attrs.insert(
        "named".to_string(),
        Value::hash_bare_values(ValueMap::default()),
    );
    if failed {
        attrs.insert("__failed_match__".to_string(), Value::TRUE);
    }
    if cursor_class != "Match" {
        attrs.insert(
            crate::value::match_view::CURSOR_MATCH_MARKER.to_string(),
            Value::TRUE,
        );
    }
    Value::make_instance(Symbol::intern(cursor_class), attrs)
}

/// The `(orig, start, anchored)` triple a cursor argument denotes, or
/// `None` when `value` is not a cursor. `anchored` is rakudo's
/// `$!from != -1`: a `:p` cursor matches exactly at its position, a `:c`
/// cursor scans forward from it.
///
/// Only an EXPLICIT `$!from == -1` unanchors. Anchoring is what every
/// pre-existing caller of a Match-as-cursor means (`regex_token_method`'s
/// custom-HOW subrule dispatch above all), so a Match that carries no
/// `from` at all must keep it rather than silently start scanning.
pub(crate) fn cursor_call_position(value: &Value) -> Option<(String, usize, bool)> {
    if !value.is_match_instance() {
        return None;
    }
    let orig = value.match_orig()?.to_string_value();
    let pos = value.match_to().unwrap_or(0);
    let start = usize::try_from(pos).ok()?;
    let anchored = value.match_from() != Some(CURSOR_NOT_STARTED);
    Some((orig, start, anchored))
}

/// The `(orig, pos, anchored)` triple of the grammar instance a method
/// subrule is invoked on (`try_regex_subrule_as_method`): a plain
/// instance, not a Match, that carries the in-progress `orig`/`pos`.
/// `self.tok` inside such a method continues from that position.
pub(crate) fn subrule_invocant_position(value: &Value) -> Option<(String, usize, bool)> {
    let ValueView::Instance { attributes, .. } = value.view() else {
        return None;
    };
    let attrs = attributes.as_map();
    let orig = attrs.get("orig")?;
    if !matches!(orig.view(), ValueView::Str(_)) {
        return None;
    }
    let pos = usize::try_from(attrs.get("pos")?.as_int()?).ok()?;
    Some((orig.to_string_value(), pos, true))
}

/// Record `regexsub` (rakudo's `$!regexsub`) on a cursor. Identity is
/// preserved: a cursor is handed straight to user code, and the rebuild
/// the stamp forces must not mint a new `Match` id under it.
fn stamp_cursor_regexsub(cursor: Value, regexsub: &Value) -> Value {
    cursor
        .match_with_attrs_keeping_id(vec![(
            crate::value::match_view::CURSOR_REGEXSUB_ATTR,
            regexsub.clone(),
        )])
        .unwrap_or(cursor)
}

/// The class a cursor reports (`Match`, or a grammar's own type). Every
/// cursor that reaches this protocol is an eager `Instance` — one
/// `!cursor_init` minted, or one already carrying a stamped regexsub — so
/// the instance's own class name is the answer. `match_dispatch_class`
/// answers only for a still-lazy `Match`, which is why it is the fallback
/// rather than the first choice.
fn cursor_class_of(cursor: &Value) -> String {
    match cursor.view() {
        ValueView::Instance { class_name, .. } => class_name.resolve(),
        _ => cursor.match_dispatch_class().to_string(),
    }
}

/// The cursor a failed match yields: rakudo leaves `$!from` at the position
/// the attempt started from and sets `$!pos` to [`CURSOR_FAIL_POS`].
pub(crate) fn cursor_failure(cursor_class: &str, orig: &str, start: usize) -> Value {
    make_cursor_value(cursor_class, orig, start as i64, CURSOR_FAIL_POS, true)
}

/// How many positional arguments the regex that `defs` declares needs, and how
/// many it takes (`None`: any number), without the cursor.
// Cost: O(p), p = parameters.
pub(super) fn regex_parameter_counts(
    defs: &[std::sync::Arc<crate::ast::FunctionDef>],
) -> (usize, Option<usize>) {
    let Some(def) = defs.first() else {
        return (0, Some(0));
    };
    let params = def.param_defs.iter().filter(|param| !param.named);
    let required = params
        .clone()
        .filter(|param| !param.slurpy && param.default.is_none() && !param.optional_marker)
        .count();
    let slurpy = params.clone().any(|param| param.slurpy);
    (required, (!slurpy).then(|| params.count()))
}
