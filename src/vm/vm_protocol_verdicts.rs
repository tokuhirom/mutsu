//! The verdicts of the `Nil` and `Failure` dispatch protocol steps
//! (ADR-21132 D2): which calls on a `Nil` invocant warn, refuse or absorb, and
//! the `X::Multi::NoMatch` of printing an unhandled `Failure` with an
//! argument. [`Interpreter::dispatch_protocol_steps`] (`vm_dispatch_protocol.rs`)
//! asks them; they test method names because they are protocol steps, not
//! rows, and they live here rather than in the call-method ops so those ops
//! hold no by-name test of their own (ADR-21132 D6 condition 2).

use super::*;
use crate::value::ValueMap;
/// The pre-dispatch verdicts for a method call on a `Nil` invocant that resolve
/// to an error or a warn-and-resume rather than normal dispatch, shared by the
/// scalar `MethodCall` opcode and the named-receiver `CallMethodMut` opcode
/// (`my $v := Nil; $v.Int` must warn exactly like `Nil.Int`):
///
/// - element mutators (`BIND-POS`, `STORE`, ...) → hard error;
/// - numeric coercions warn "Use of Nil in numeric context" and resume with
///   the corresponding numeric *zero* — raku's `Nil.Int` is `0` (defined),
///   `Nil.Num` is `0e0`, `Nil.Rat` is `0.0`, `Nil.Real` is `0`, etc. — NOT
///   the type object;
/// - the Real methods that numify their invocant (`abs`, `floor`, `ceiling`,
///   `round`, `truncate`, `sign`) treat Nil as the numeric zero: they warn and
///   resume with the method applied to 0 — which is 0 (an Int) for every one
///   of these. The other numeric methods (`sin`, `log2`, `is-prime`) warn and
///   answer for `0` too; `sqrt`/`exp`/`log` are `Cool:D`-only and refuse
///   `Nil` with X::Multi::NoMatch;
/// - string coercion (`Str`/`Stringy`) warns "Use of Nil in string context"
///   and resumes with the empty string (`.gist` and `.raku` do NOT warn — they
///   render "Nil" and stay on normal dispatch); `join` does the same;
/// - `ords` warns and resumes to an empty Seq; `chrs` warns and resumes to a
///   single null byte.
///
/// A pre-dispatch verdict for a method call on a `Nil` invocant: either a
/// hard, unconditional error, or a warn-and-resume coercion whose caller must
/// route the warning through [`Interpreter::raise_resumable_warning`] instead
/// of just propagating a bare [`RuntimeError`] — see that method's doc
/// comment for why a raw `warn_signal_with_resume` error is unsafe at an
/// op-level warn site (it is NOT recognized as a catchable `CX::Warn` by a
/// `CONTROL { when CX::Warn { ... } }` handler; `roast/packages/Test-Helpers`'s
/// `Test::Util::warns-like` relies on exactly that mechanism, so a Nil
/// coercion warning silently vanished under it —
/// `todo/tickets/nil-method-warnings-are-not-a-resumable-cx-warn.md`).
/// The coercions `Nil` inherits from `Cool` whose zero-argument form
/// `nil_predispatch_verdict` answers (a warning and a zero).
const NIL_COOL_COERCIONS: &[&str] = &[
    "Rat", "FatRat", "Num", "Complex", "Real", "abs", "floor", "ceiling", "round", "truncate",
    "sign", "Stringy", "ords", "Version",
];

pub(crate) enum NilPredispatchVerdict {
    Error(RuntimeError),
    Warn {
        message: std::borrow::Cow<'static, str>,
        resume: Value,
    },
}

/// Returns `None` for every other method: the callers keep their own handling
/// for autovivification (`push`/`append`/...), the methods Nil genuinely
/// defines, and the Nil-absorbing catch-all / post-dispatch FALLBACK absorb.
/// `no_args` is true when the call has no arguments (the coercion arms only
/// apply to the 0-ary form; an argument makes them fall through unchanged).
pub(crate) fn nil_predispatch_verdict(
    method: &str,
    args: &[Value],
) -> Option<NilPredispatchVerdict> {
    let no_args = args.is_empty();
    match method {
        // `Cool` defines these, so `Nil` (a `Cool` type object) does not absorb
        // them: the call fails the multi signature instead.
        "uniprop" | "uniprops" | "unival" | "univals" | "unimatch" | "uniname" => {
            let profile: String = args
                .iter()
                .filter(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
                .map(|a| format!("{}:D", crate::value::types::what_type_name(a)))
                .collect::<Vec<_>>()
                .join(", ");
            Some(NilPredispatchVerdict::Error(
                crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                    method,
                    "Nil",
                    false,
                    &profile,
                    &[],
                ),
            ))
        }
        "Rat" | "FatRat" | "Num" | "Complex" | "Real" if no_args => {
            let zero = match method {
                "Real" => Value::int(0),
                "Num" => Value::num(0.0),
                "Rat" => crate::value::make_rat(0, 1),
                "FatRat" => crate::value::make_big_fat_rat(0.into(), 1.into()),
                "Complex" => Value::complex(0.0, 0.0),
                _ => unreachable!(),
            };
            Some(NilPredispatchVerdict::Warn {
                message: "Use of Nil in numeric context".into(),
                resume: zero,
            })
        }
        // `Cool.round($scale)` is `self.Numeric.round($scale)`: `Nil.Numeric`
        // warns and is `0`, which then rounds to the scale (`0.0` for `0.1`).
        "round" if args.len() == 1 && !args[0].is_string_pair_value() => {
            let rounded =
                crate::builtins::method_table::scalars::cool_real::round_to(&Value::int(0), args)?;
            Some(match rounded {
                Ok(resume) => NilPredispatchVerdict::Warn {
                    message: "Use of Nil in numeric context".into(),
                    resume,
                },
                Err(err) => NilPredispatchVerdict::Error(err),
            })
        }
        "abs" | "floor" | "ceiling" | "round" | "truncate" | "sign" | "UInt" if no_args => {
            Some(NilPredispatchVerdict::Warn {
                message: "Use of Nil in numeric context".into(),
                resume: Value::int(0),
            })
        }
        // `Any` declares the aggregates for a defined invocant only.
        "sum" | "min" | "max" | "minmax" if no_args => Some(NilPredispatchVerdict::Error(
            crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                method,
                "Nil",
                false,
                "",
                &[],
            ),
        )),
        // `Cool` declares these for a defined invocant only.
        "sqrt" | "exp" | "log" | "chr" => Some(NilPredispatchVerdict::Error(
            crate::runtime::methods_signature_errors::make_multi_no_match_error_detailed(
                method,
                "Nil",
                false,
                "",
                &[],
            ),
        )),
        // The rest of `Cool`'s numeric methods are `self.Numeric.METHOD`.
        _ if no_args && crate::runtime::undefined_numeric::is_numeric_family(method) => {
            let answer =
                crate::runtime::undefined_numeric::answer_for_zero(&Value::int(0), method, args)?;
            Some(match answer {
                Ok(resume) => NilPredispatchVerdict::Warn {
                    message: "Use of Nil in numeric context".into(),
                    resume,
                },
                Err(err) => NilPredispatchVerdict::Error(err),
            })
        }
        // `Cool.Version` is `Version.new(self.Str)`.
        "Version" if no_args => Some(NilPredispatchVerdict::Warn {
            message: "Use of Nil in string context".into(),
            resume: Value::version(Vec::new(), false, false),
        }),
        "Stringy" if no_args => Some(NilPredispatchVerdict::Warn {
            message: "Use of Nil in string context".into(),
            resume: Value::str(String::new()),
        }),
        // `Nil.join` / `Nil.join($sep)` joins the one stringified `Nil`.
        "join" => Some(NilPredispatchVerdict::Warn {
            message: "Use of Nil in string context".into(),
            resume: Value::str(String::new()),
        }),
        "ords" if no_args => Some(NilPredispatchVerdict::Warn {
            message: "Use of Nil in string context".into(),
            resume: Value::seq(vec![]),
        }),
        _ => None,
    }
}

/// Whether the scalar `MethodCall` dispatch absorbs a call of `method` on a
/// `Nil` invocant (answers `Nil`) once `Nil`'s own rows, its refused calls
/// and the Cool-coercion verdicts (`nil_predispatch_verdict`) have declined:
/// `false` for the names `Nil` answers through normal dispatch. The one list:
/// the protocol's `nil-absorb` step (`Interpreter::nil_protocol_step`, which
/// the scalar call and the hyper-method leaf share) and the early lane
/// (`try_nil_absorb_lane`) both read it, so they cannot drift.
// Cost: O(1).
pub(crate) fn nil_dispatch_absorbs(method: &str, args: &[Value]) -> bool {
    match method {
        // Any:U autovivification: `Any`'s growing rows build the
        // fresh Array of a runtime-undefined value (an
        // out-of-range element `@a[5]`), which the indexed-method
        // writeback path then stores back (ADR-11276 §9.164). A
        // *literal* `Nil.push` is rejected at compile time (see
        // compile_expr in the compiler).
        "push" | "append" | "unshift" | "prepend" => false,
        "defined" | "Bool" | "so" | "not" | "gist" | "raku" | "WHAT" | "WHICH" | "WHERE"
        | "HOW" | "WHY" | "VAR" | "DEFINITE" | "isa" | "does" | "can" | "^name" | "^mro"
        | "^pun" | "new" | "bless" | "clone" | "item" | "self" | "sink" | "take" | "pending"
        | "Capture" => false,
        // List/iteration methods inherited from Any: Nil behaves
        // like a single undefined item (e.g. `Nil.grep(*.defined)`
        // is an empty Seq, `Nil.map(*.so)` is `(False)`), NOT a
        // Nil-absorbing no-op. Falling through routes these to the
        // normal dispatch, which treats Nil as a 1-element list.
        // This matters now that `for Nil { }` runs one iteration:
        // a Nil-returning `.grep` would otherwise iterate once over
        // Nil instead of zero times over an empty Seq.
        "grep" | "map" | "first" | "sort" | "reverse" | "list" | "List" | "Slip" | "flat"
        | "Seq" | "cache" | "head" | "tail" | "elems" | "is-lazy" => false,
        "eager" | "unique" | "repeated" | "squish" | "end" | "any" | "all" | "one" | "none"
        | "fmt" | "Array" | "combinations" | "permutations" | "pairup" | "skip"
            if args.is_empty() =>
        {
            false
        }
        "fmt" | "skip" | "combinations" | "pick" | "roll" | "flatmap" | "classify"
        | "categorize" | "nodemap" | "deepmap" | "duckmap" | "split"
            if args.len() == 1 =>
        {
            false
        }
        "unique" | "squish" | "repeated"
            if args
                .iter()
                .all(|arg| matches!(arg.view(), ValueView::Pair(..))) =>
        {
            false
        }
        "collate" | "Supply" if args.is_empty() => false,
        // `.hash` is `Any`'s Associative coercion: `Nil.hash` is
        // the empty Hash `{}` (raku: `Nil.hash.WHAT` is `(Hash)`),
        // not an absorbed Nil.
        "hash" => false,
        // `Nil.Hash` is the empty hash and `Nil.Map` has an odd element.
        "Hash" | "Map" if args.is_empty() => false,
        // Any's key/value views (`keys`, `values`, `kv`, `pairs`,
        // `antipairs`, `invert`) on an undefined invocant are the
        // empty List — raku: `Nil.keys` is `()` — not an absorbed
        // Nil.
        "keys" | "values" | "kv" | "pairs" | "antipairs" | "invert" if args.is_empty() => false,
        // I/O routines print rather than absorb: `Nil.say` /
        // `Nil.note` emit the gist "Nil" (and return True), while
        // `Nil.put` / `Nil.print` coerce via `.Str`, warning "Use of
        // Nil in string context" and printing the empty string.
        // Route them to the normal dispatch (dispatch_say/note/
        // put/print), the same as the `say Nil` sub form. (A
        // positional arg — `Nil.say("x")` — is a separate
        // X::Multi::NoMatch case handled by the catch-all below.)
        "say" | "note" | "put" | "print" if args.is_empty() => false,
        // `Nil` is `Cool`, so `.IO` is a real method: `Nil.IO`
        // is the `IO::Path` type object (#9495).
        "IO" if args.is_empty() => false,
        // `Any:U`'s `EXISTS-POS`/`EXISTS-KEY` answer `False`
        // (#13294).
        "EXISTS-POS" | "EXISTS-KEY" => false,
        _ => true,
    }
}

impl Interpreter {
    /// The answer of `Nil`'s own method `method` (its rows, `nil_own.rs`), or
    /// `None` when `Nil` declares no candidate for these arguments.
    // Cost: O(1) to find the row, plus the handler's own cost.
    pub(crate) fn nil_own_row(
        &mut self,
        method: &str,
        args: &[Value],
    ) -> Option<Result<Value, RuntimeError>> {
        if method == "ACCEPTS" {
            return Some(crate::builtins::method_table::collections::nil_own::accepts(self, args));
        }
        crate::builtins::method_table::invoke_owner(self, &["Nil"], method, args, || Value::NIL)
    }
}

/// The bind failure of a call to one of `Nil`'s own methods that none of
/// its candidates binds (`Nil.Str(1)`, `Nil.uc(1, 2)`, `Nil.Numeric(1)`),
/// #18575: Rakudo reaches `Nil`'s `FALLBACK` only for a name no candidate
/// declares. Asked after [`crate::runtime::Interpreter::nil_own_row`] declined, for a name `Nil`
/// has rows for: their signatures are Rakudo's `Nil` candidates, and the
/// inherited `Cool:D`/`Mu:D` ones never bind the undefined `Nil`, so a
/// missed row is a refused call. A multi answers as Rakudo's dispatcher
/// does (its bounded proto's "Too many positionals", else
/// `X::Multi::NoMatch`); an only method fails its own bind.
// Cost: O(r + a + c), r = `Nil`'s rows of `method`, a = arguments, c =
// the candidate signatures listed.
pub(crate) fn nil_refused_call(method: &str, args: &[Value]) -> Option<RuntimeError> {
    let positionals = args
        .iter()
        .filter(|arg| !arg.is_string_pair_value())
        .count();
    // The coercions `Nil` inherits from `Cool` (`nil_predispatch_verdict`
    // answers their bound forms) refuse the positionals none of `Cool`'s
    // candidates takes; `round($scale)` binds one (#18591).
    let cool_coercion = positionals > 0
        && NIL_COOL_COERCIONS.contains(&method)
        && !(method == "round" && positionals == 1);
    // `Cool.fmt($format)` has no candidate with a separator.
    let separated_fmt = method == "fmt" && positionals == 2;
    let declared = cool_coercion || separated_fmt || {
        // Interned once, not once per probed arity.
        let nil = crate::sym!("Nil");
        let method_sym = crate::symbol::Symbol::intern(method);
        (0..=7)
            .any(|arity| crate::builtins::method_table::owner_row(nil, method_sym, arity).is_some())
    };
    if !declared {
        return None;
    }
    if let Some(err) = crate::runtime::methods_signature_errors::builtin_multi_arity_mismatch(
        &Value::NIL,
        method,
        args,
    ) {
        return Some(err);
    }
    let got = args
        .iter()
        .filter(|arg| !arg.is_string_pair_value())
        .count()
        + 1;
    Some(RuntimeError::new(
        crate::runtime::types::arity_message::too_many_positionals(1, 1, got),
    ))
}

/// The `X::Multi::NoMatch` of `.print(arg)` / `.say(arg)` / `.put(arg)` /
/// `.note(arg)` on an unhandled Failure, which must not explode it: `Mu`'s
/// candidates take no positional. Shared by `CallMethod` and
/// `CallMethodMut` (a Failure held in a variable).
// Cost: O(a), a = arguments.
pub(super) fn failure_print_no_match(
    method: &str,
    target: &Value,
    args: &[Value],
) -> Option<RuntimeError> {
    if matches!(method, "print" | "say" | "put" | "note")
        && args
            .iter()
            .any(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
        && let ValueView::Instance { class_name, .. } = target.view()
        && crate::value::failure_class::is_failure_class(class_name)
        && !target.is_failure_handled()
    {
        return Some(print_routine_no_match_error(method, target, args));
    }
    None
}

/// Build an X::Multi::NoMatch error for a `print`/`say`/`put`/`note` call
/// made with a positional argument on an invocant whose only candidate is
/// the default `(Mu: *%_)` one. The `capture` attribute carries the full
/// call capture (invocant + arguments) so a `capture => { ... }` matcher
/// can inspect it (e.g. `$_[0] ~~ Failure`).
pub(super) fn print_routine_no_match_error(
    method: &str,
    target: &Value,
    args: &[Value],
) -> RuntimeError {
    let invocant_type = crate::value::types::what_type_name(target);
    let arg_profile: Vec<String> = args
        .iter()
        .filter(|a| !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)))
        .map(|a| {
            let tn = crate::value::types::what_type_name(a);
            if a.is_nil() { tn } else { format!("{}:D", tn) }
        })
        .collect();
    // The invocant is an unhandled Failure, which is undefined: `Failure:U`.
    let message = format!(
        "Cannot resolve caller {}({}:U: {}); none of these signatures matches:{}",
        method,
        invocant_type,
        arg_profile.join(", "),
        crate::runtime::builtin_method_sigs::candidate_lines(&invocant_type, method),
    );
    let mut positional = vec![target.clone()];
    for a in args {
        if !matches!(a.view(), ValueView::Pair(..) | ValueView::ValuePair(..)) {
            positional.push(a.clone());
        }
    }
    let capture = Value::capture(positional, ValueMap::default());
    let mut attrs = std::collections::HashMap::new();
    attrs.insert("message".to_string(), Value::str(message.clone()));
    attrs.insert("capture".to_string(), capture);
    let mut err = RuntimeError::new(message);
    err.exception = Some(Box::new(Value::make_instance(
        crate::sym!("X::Multi::NoMatch"),
        attrs,
    )));
    err
}
