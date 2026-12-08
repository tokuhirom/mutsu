use super::*;
use crate::symbol::Symbol;
use crate::value::ValueMap;
use crate::value::types::is_stash_class_name;

/// True when a method call on `Nil` is absorbed by Raku's `Nil.FALLBACK` — i.e.
/// `Nil` does not actually define it, so the call yields `Nil` instead of a
/// "No such method" error (`Nil.ast` is `Nil`).
///
/// The listed names are the ones `Nil` really answers (or answers specially):
/// they must reach normal dispatch / their own handling instead of being
/// absorbed. This mirrors, and is kept in sync with, the `target.is_nil()`
/// match in the `MethodCall` opcode handler below; the hyper-method leaf
/// (`».foo`) consults it so `(Nil,)».ast` agrees with `Nil.ast`.
pub(crate) fn nil_absorbs_method(method: &str) -> bool {
    !matches!(
        method,
        // Mutators that error on a Nil invocant.
        "BIND-POS"
            | "BIND-KEY"
            | "ASSIGN-POS"
            | "ASSIGN-KEY"
            | "STORE"
            // Any:U autovivification.
            | "push"
            | "append"
            | "unshift"
            | "prepend"
            // Introspection/coercion Nil genuinely defines.
            // Cool's Unicode methods: a Nil invocant fails their signature.
            | "uniprop"
            | "uniprops"
            | "unival"
            | "univals"
            | "unimatch"
            | "uniname"
            | "defined"
            | "Bool"
            | "so"
            | "not"
            | "gist"
            | "Str"
            | "raku"
            | "WHAT"
            | "WHICH"
            | "WHERE"
            | "HOW"
            | "WHY"
            | "VAR"
            | "DEFINITE"
            | "isa"
            | "does"
            | "can"
            | "^name"
            | "^mro"
            | "^pun"
            | "new"
            | "bless"
            | "clone"
            | "item"
            | "self"
            | "sink"
            | "take"
            | "pending"
            // `Mu.Capture`: `Nil.Capture` is `\()` (#18778).
            | "Capture"
            // List/iteration methods inherited from Any.
            | "grep"
            | "map"
            | "first"
            | "sort"
            | "reverse"
            | "list"
            | "List"
            | "Slip"
            | "flat"
            | "Seq"
            | "cache"
            | "head"
            | "tail"
            | "elems"
            // `.hash` is `Any`'s Associative coercion: `Nil.hash` is the empty
            // Hash `{}`, not an absorbed Nil (raku: `Nil.hash.WHAT` is `(Hash)`).
            | "hash"
            // Any's key/value views: on an undefined invocant they are the
            // empty List (raku: `Nil.keys` is `()`), not an absorbed Nil.
            | "keys"
            | "values"
            | "kv"
            | "pairs"
            | "antipairs"
            | "invert"
            // Numeric/string coercions that warn rather than absorb.
            | "Rat"
            | "FatRat"
            | "Int"
            | "Num"
            | "Complex"
            | "ords"
            | "chrs"
            // `Nil` is `Cool`: `Nil.IO` is the `IO::Path` type object.
            | "IO"
            // `Any:U`'s subscript existence tests: `Nil.EXISTS-POS(0)` is `False`.
            | "EXISTS-POS"
            | "EXISTS-KEY"
    )
    // NOTE: the numify-to-0 Real methods (abs/floor/ceiling/round/truncate/sign)
    // are deliberately NOT listed above. Their warn+resume handling lives only in
    // the scalar `MethodCall` opcode path, not in `try_native_method`, so the
    // hyper leaf (`».abs`) would raise "No such method" if it declined to absorb
    // them. Absorbing to Nil in the hyper path keeps the pre-existing behavior
    // (the same gap the Int/Rat/Num coercions above have for `(Nil,)».Int`);
    // making the hyper path warn+resume is a separate follow-up.
}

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
///   of these. (`sqrt`/`exp`/`log` are `Cool:D`-only and error on Nil:U; they
///   stay in the callers' Nil-absorbing catch-all — matching raku's
///   X::Multi::NoMatch is a separate follow-up.);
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
    "sign", "Stringy", "ords",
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
        "abs" | "floor" | "ceiling" | "round" | "truncate" | "sign" if no_args => {
            Some(NilPredispatchVerdict::Warn {
                message: "Use of Nil in numeric context".into(),
                resume: Value::int(0),
            })
        }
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
/// `false` for the names `Nil` answers through normal dispatch. Shared by that
/// dispatch and its early lane (`try_nil_absorb_lane`), so the two cannot
/// drift.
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
        | "Seq" | "cache" | "head" | "tail" | "elems" => false,
        // `.hash` is `Any`'s Associative coercion: `Nil.hash` is
        // the empty Hash `{}` (raku: `Nil.hash.WHAT` is `(Hash)`),
        // not an absorbed Nil. Mirrors `nil_absorbs_method` above.
        "hash" => false,
        // Any's key/value views (`keys`, `values`, `kv`, `pairs`,
        // `antipairs`, `invert`) on an undefined invocant are the
        // empty List — raku: `Nil.keys` is `()` — not an absorbed
        // Nil. Mirrors `nil_absorbs_method` above.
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
        // is the `IO::Path` type object (#9495). Mirrors
        // `nil_absorbs_method` above.
        "IO" if args.is_empty() => false,
        // `Any:U`'s `EXISTS-POS`/`EXISTS-KEY` answer `False`
        // (#13294). Mirrors `nil_absorbs_method` above.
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
        crate::builtins::method_table::invoke_owner(self, &["Nil"], method, args, || Value::NIL)
    }

    /// The bind failure of a call to one of `Nil`'s own methods that none of
    /// its candidates binds (`Nil.Str(1)`, `Nil.uc(1, 2)`, `Nil.Numeric(1)`),
    /// #18575: Rakudo reaches `Nil`'s `FALLBACK` only for a name no candidate
    /// declares. Asked after [`Self::nil_own_row`] declined, for a name `Nil`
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
        let declared = cool_coercion || {
            // Interned once, not once per probed arity.
            let nil = crate::symbol::Symbol::intern("Nil");
            let method_sym = crate::symbol::Symbol::intern(method);
            (0..=7).any(|arity| {
                crate::builtins::method_table::owner_row(nil, method_sym, arity).is_some()
            })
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

    /// Rendering (`.raku`, `.gist`) a Rakudo metarole (`Metamodel::Naming`), or
    /// a junction of them, dies: it is an NQP-level object whose `HOW` has no
    /// `find_method`. `Kind`'s naming relies on that to fall back to the type
    /// name (`Kind[Junction]`).
    // Cost: O(v), v = values of a junction target; O(1) otherwise.
    pub(super) fn metarole_render_failure(
        method: &str,
        target: &Value,
    ) -> Result<(), RuntimeError> {
        // `NQPMu` (the bootstrap type of an unbound `my ::T $x`) has no `Mu`
        // methods beyond the meta-object ones; the native `gist`/`raku` lanes
        // would otherwise answer before the dispatcher's gate sees it.
        // Tag-probed: `view()` of a lazy Match would materialize it.
        if target.is_package_value()
            && matches!(target.view(), ValueView::Package(name) if name == crate::sym!("NQPMu"))
            && matches!(
                method,
                "raku" | "gist" | "perl" | "Str" | "say" | "put" | "print"
            )
        {
            return Err(
                crate::runtime::methods_signature_errors::make_method_not_found_error(
                    method, "NQPMu", false,
                ),
            );
        }
        if !matches!(method, "raku" | "gist") {
            return Ok(());
        }
        let is_metarole = |v: &Value| {
            matches!(v.view(), ValueView::Package(name)
                if crate::runtime::types::metamodel_how_roles::metarole_bare_name(name.as_str()).is_some())
        };
        let hit = match target.view() {
            ValueView::Junction { values, .. } => values.iter().any(is_metarole),
            _ => is_metarole(target),
        };
        if hit {
            return Err(RuntimeError::new(
                "Cannot find method 'find_method' on object of type NQPParametricRoleHOW",
            ));
        }
        Ok(())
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
            return Some(Self::print_routine_no_match_error(method, target, args));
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
            Symbol::intern("X::Multi::NoMatch"),
            attrs,
        )));
        err
    }

    /// Fast path for a 0-arg public attribute-accessor read on an Instance
    /// (`$obj.x`). Returns `Some(value)` to push when it handled the call, or
    /// `None` to fall through to full method dispatch.
    ///
    /// This is a *pure read*: it never mutates the invocant and needs no
    /// invocant write-back, so it is valid from both the non-mut (`CallMethod`)
    /// and mut (`CallMethodMut`) opcodes. `$obj.x` on a *variable* compiles to
    /// `CallMethodMut` (for potential invocant write-back), so without this
    /// shared helper every accessor read on a lexical fell back to the
    /// interpreter -- the dominant method fallback in `method-call.raku`
    /// (`x`/`y` = 20000 fallbacks). See docs/vm-decoupling.md.
    ///
    /// Restricted to scalar attribute values: an `@.x` / `%.x` accessor must
    /// register container type metadata on the returned value (so later typed
    /// push/insert is enforced), which only the interpreter accessor path does,
    /// so Array/Hash values fall through.
    pub(super) fn try_fast_accessor_read(
        &mut self,
        target: &Value,
        method_sym: crate::symbol::Symbol,
        args: &[Value],
        has_modifier: bool,
        quoted: bool,
        want_ref: bool,
    ) -> Option<Result<Value, RuntimeError>> {
        // A quoted name (`$obj."$name"()`) addresses the same accessor as the
        // bare one, except for a MOP pseudo-method name, which a quoted call
        // sends to a user method of that name: that one is taken here only
        // when a container was asked for, which nothing but this path can
        // hand back.
        let method = method_sym.as_str();
        if !args.is_empty() || has_modifier || (Self::quoting_matters(quoted, method) && !want_ref)
        {
            return None;
        }
        // A lazy Match reads on only for a declared accessor of its grammar
        // (the attribute map is then needed): asked on its class, since
        // `view()` materializes it (#12917).
        if let Some(class) = target.match_lazy_class_sym()
            && !matches!(
                self.resolve_user_method_or_accessor_sym(class.as_str(), method_sym),
                Some(crate::runtime::UserMethodOrAccessor::Accessor)
            )
        {
            return None;
        }
        let ValueView::Instance {
            attributes,
            class_name,
            ..
        } = target.view()
        else {
            return None;
        };
        let cn = class_name.as_str();
        // Every gate below is a registry probe; when all of them pass for this
        // `(class, method)` the memoized answer skips straight to the read.
        if !self.accessor_read_is_plain(class_name, method_sym) {
            // A wrapped accessor must use the full dispatch path so its wrapper's
            // `callsame` can reach the accessor terminal. The pure read below has
            // no dispatch frame and would otherwise bypass the wrapper entirely.
            if let Some(owner) = self.attribute_accessor_owner(cn, method)
                && self
                    .registry()
                    .method_wrap_chain(owner.as_str(), method, 0)
                    .is_some()
            {
                return None;
            }
            // CStruct fields live in native memory rather than the instance's
            // attribute map. Resolve their generated accessors before the builtin
            // method-name exclusions below, so fields such as `first` and `gist`
            // shadow inherited methods just like ordinary public attributes do.
            // An explicit method with the same name still wins the resolver race.
            //
            // The accessor is looked up under the class's *registered* name, not the
            // handle's: `nativecast` tags a handle with the short base name, so a
            // CStruct declared inside a module (`MoarVM::Guts::REPRs::MVMArrayB`) is
            // reached as `MVMArrayB` and the attribute lookup would miss. Only field
            // names that also name a builtin ever noticed — `MVMArrayB.elems`
            // answered `1` and `.any` built a Junction, which is how
            // `NativeHelpers::Blob` came away with a junction instead of a body.
            if let Some(registered) = self.cstruct_class_name(cn)
                && matches!(
                    self.resolve_user_method_or_accessor_sym(&registered, method_sym),
                    Some(crate::runtime::UserMethodOrAccessor::Accessor)
                )
            {
                // An `is rw` field asked for as a location (`$!content.top` as an
                // `is rw` routine's tail, a `:=` bind) is a native attribute
                // reference into the struct, not a copy of its value.
                if want_ref
                    && self
                        .collect_class_attributes(&registered)
                        .iter()
                        .any(|attr| attr.is_public && attr.name == method && attr.is_rw)
                    && let Some(reference) = self.cstruct_field_ref(target, method)
                {
                    return Some(Ok(reference));
                }
                return self.cstruct_field_value(target, method).map(Ok);
            }
            if super::vm_accessor_read_plan::accessor_fast_read_excluded(method) {
                return None;
            }
            // The fast accessor read proceeds only when the public attribute
            // accessor wins the per-MRO-level race against user methods of the
            // same name: an explicit method at the same or a more-derived level
            // overrides the accessor (bail to full dispatch), while a child's
            // accessor shadows a parent's method and a class accessor beats a
            // role-composed method at its own level (6.c S14-roles/attributes.t
            // "Class prioritization"). This gate also keeps private attributes
            // private: `has $!secret` is stored under the `secret!` key and never
            // reports as a public accessor, so reading it by the bare name falls
            // through to the interpreter (which denies the access).
            if !matches!(
                self.resolve_user_method_or_accessor_sym(cn, method_sym),
                Some(crate::runtime::UserMethodOrAccessor::Accessor)
            ) {
                return None;
            }
        }
        // `:=` bind RHS / `.VAR` chain / `is rw` routine tail: return the
        // attribute slot's container identity (promoting the slot to a shared
        // `ContainerRef` cell) instead of a value copy. The consumer is shared
        // with the wrapped-accessor terminal (`rw_accessor_container`); when it
        // declines (a read-only or aggregate accessor) the plain read below
        // answers, as raku's decontainerized value does.
        if want_ref && let Some(cell_val) = self.rw_accessor_container(target, cn, method) {
            return Some(Ok(cell_val));
        }
        // Public accessor confirmed. Read its backing value, stored under the
        // public name or the `!`-suffixed private storage name. This mirrors the
        // long-standing non-mut fast path (which returned the value regardless of
        // type); extending it to the mut path means an accessor read on a
        // *variable* (`$obj.x`, compiled as CallMethodMut) no longer falls back
        // to the interpreter.
        let out = {
            let map = attributes.as_map();
            match map.get_vivify(method) {
                Some(v) => Some(v.clone()),
                None => map.get(format!("{}!", method).as_str()).cloned(),
            }
        };
        match out {
            Some(v) => {
                // A slot promoted to a `ContainerRef` cell (a prior `:=` bind /
                // `.VAR` mixin) is transparent to a plain accessor read.
                let out = v.deref_container();
                // A Proxy in the slot (AttrX::Mooish's lazy attribute) is read
                // through by a non-rw accessor: FETCHed here, through the VM's
                // closure call, as the full dispatch's accessor read does it
                // (the full dispatch reached that read only through the
                // interpreter's method cascade, ~#18267). An `is rw` accessor
                // hands the Proxy itself back, as before.
                let out = if out.is_proxy_value()
                    && !self
                        .collect_class_attributes(cn)
                        .into_iter()
                        .any(|attr| attr.is_public && attr.name == method && attr.is_rw)
                {
                    match self.auto_fetch_proxy(&out) {
                        Ok(fetched) => fetched,
                        Err(e) => return Some(Err(e)),
                    }
                } else {
                    out
                };
                // Array/Hash reads need the declared type metadata, and a Seq
                // read needs to distinguish a plain accessor (decontainerize)
                // from `is rw` (keep its Scalar itemization). Other scalar
                // reads skip the MRO attribute collection (#10229).
                let attr = if matches!(
                    out.view(),
                    ValueView::Array(..) | ValueView::Hash(_) | ValueView::Seq(_)
                ) {
                    self.find_public_class_attribute(cn, method)
                } else {
                    None
                };
                // The generated accessor decontainerizes: `self.a`/`$obj.a`
                // (unlike `$!a`, which preserves the store's own item-ness)
                // never returns an itemized Array/Hash, UNLESS the accessor is
                // `is rw` -- an `is rw` accessor hands back the writable
                // Scalar itself, item-ness included (`Type/Attribute.rakudoc`:
                // "the default accessor... will return a writable value";
                // `objects.rakudoc`: "there is a difference between self.a
                // and $.a, since the latter will itemize" for the DEFAULT,
                // read-only accessor).
                let out = if attr.as_ref().is_some_and(|a| a.is_rw) {
                    out
                } else {
                    Self::accessor_read_value('$', out)
                };
                if let Some(msg) = self.class_attribute_deprecated(cn, method) {
                    loan_env!(self, check_deprecation_for_method(method, &cn, &msg));
                }
                // Aggregate accessors are normally kept on the interpreter
                // path because their declared element type must travel with
                // the returned container. The fast scalar accessor path also
                // reaches them for a zero-argument read, however; attach the
                // declaration here so a typed parameter sees `@.attr` as a
                // typed container instead of inferring its type from values.
                if matches!(out.view(), ValueView::Array(..) | ValueView::Hash(_))
                    && attr.is_some_and(|attr| matches!(attr.sigil, '@' | '%'))
                    // A stored container that already carries its element type
                    // is returned as is: re-tagging a shared `Arc` whose
                    // metadata spelling differs (`Array[Str:D]` against the
                    // attribute's `Str:D`) copies it, so every read answered a
                    // fresh array and `.push`/`.append` on the result never
                    // reached the attribute (#11902).
                    && !self.has_container_type_metadata(&out)
                    && let Some(tc) = self.get_attr_type_constraint(cn, method)
                    && !matches!(tc.as_str(), "Mu" | "Any")
                {
                    let tc = self.attribute_reported_constraint(cn, method, &tc);
                    let (value_type, key_type) =
                        crate::runtime::types::split_object_hash_constraint(&tc);
                    let sigil = if matches!(out.view(), ValueView::Hash(_)) {
                        '%'
                    } else {
                        '@'
                    };
                    let info = crate::runtime::ContainerTypeInfo {
                        value_type: value_type.to_string(),
                        key_type: key_type.map(str::to_string),
                        declared_type: crate::native_types::native_array_declared_type(
                            sigil, value_type,
                        ),
                    };
                    return Some(Ok(self.tag_container_metadata(out, info)));
                }
                Some(Ok(out))
            }
            // A grammar cursor is minted without BUILD, so an unset declared
            // attribute reads as its uninitialised value (the type object, an
            // empty `@` / `%`), which the full dispatch builds (#9803).
            None if attributes.contains_key(crate::value::match_view::cursor_match_marker()) => {
                None
            }
            // Public accessor exists but the attribute is unset.
            None => Some(Ok(Value::NIL)),
        }
    }

    /// `Exception.Str`/`.gist` delegate to `self.message` (raku semantics). When a
    /// user exception supplies `message` as a *method* (e.g. composed from a
    /// parameterized role `role X[Str $e] { method message {...} }`) rather than an
    /// attribute, the native exception Str/gist fast path would otherwise read the
    /// (absent) `message` attribute and render "X::Foo with no message". Route
    /// through the user method instead. `.message` already dispatches to the user
    /// method, so it is unaffected. Returns `Ok(None)` when this case does not
    /// apply (the caller continues with normal dispatch). Shared by the CallMethod
    /// and CallMethodMut paths (`$e.Str` on a variable compiles to CallMethodMut).
    pub(super) fn try_exception_str_via_user_message(
        &mut self,
        target: &Value,
        method: &str,
        args: &[Value],
    ) -> Result<Option<Value>, RuntimeError> {
        // A Match (even of a grammar declared under `X::`) is no exception;
        // the tag answers without materializing a lazy one (#12917).
        if !matches!(method, "Str" | "gist") || !args.is_empty() || target.is_lazy_match_value() {
            return Ok(None);
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return Ok(None);
        };
        let cn = class_name.as_str();
        if !target.instance_is_exception_by_name()
            || attributes.as_map().contains_key("message")
            || !self.has_user_method(cn, "message")
            || self.has_user_method(cn, method)
        {
            return Ok(None);
        }
        let msg = self.vm_call_method_with_values(target.clone(), "message", vec![])?;
        let out = if method == "gist" {
            let bt = attributes
                .as_map()
                .get("backtrace")
                .map(|v| v.to_string_value())
                .unwrap_or_default();
            let m = msg.to_string_value();
            if bt.is_empty() {
                Value::str(m)
            } else {
                Value::str(format!("{m}\n{bt}"))
            }
        } else {
            Value::str(msg.to_string_value())
        };
        Ok(Some(out))
    }

    /// The value a method runs on when its invocant is a deferred hash-entry
    /// token (`sub f($k) is rw { %h{$k} }; f('x').push: 5`, or a variable
    /// `:=`-bound to such a token). The entry's current value, except that the
    /// push family autovivifies a MISSING entry: Raku's `Any:U` autovivification
    /// stores a fresh Array into it, so the token is written through first and
    /// the stored node is returned, which the method then mutates in place (a
    /// deferred token itself still reads `Any` after an independent write: it
    /// is not retro-bound).
    // Cost: O(1) for a one-step path, O(p) in the path length p when it writes.
    pub(super) fn hash_entry_invocant(method: &str, target: &Value) -> Value {
        if matches!(method, "push" | "append" | "unshift" | "prepend") {
            // An earlier push through the same token already stored its Array.
            let stored = target.hash_entry_locate().and_then(|t| t.peek());
            let current = match &stored {
                Some(stored) => stored.deref_container().descalarize().clone(),
                None => target.hash_entry_read(),
            };
            let missing = current.is_nil()
                || matches!(current.view(), ValueView::Package(p) if {
                    !matches!(
                        p.resolve().split('[').next().unwrap_or(""),
                        "List" | "Seq" | "Slip" | "Range" | "Hash" | "Map" | "Buf" | "Blob"
                    )
                });
            if !missing && stored.is_some() {
                return current;
            }
            if missing {
                target.hash_entry_write(Value::real_array(Vec::new()));
                if let Some(stored) = target.hash_entry_locate().and_then(|t| t.peek()) {
                    return stored.deref_container().descalarize().clone();
                }
            }
        }
        target.deref_container()
    }

    pub(super) fn exec_call_method_op(
        &mut self,
        code: &CompiledCode,
        name_idx: u32,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        self.exec_call_method_named_op(
            code,
            MethodName::from_const(code, name_idx, quoted),
            arity,
            modifier_idx,
            arg_sources_idx,
        )
    }

    /// A routine receiver some other reference composed a role into (`&code
    /// does R` in a callee, ADR-11827) is called as its current composition,
    /// so the role's methods and accessors win over the built-in ones
    /// (`&a.cache` after Memoize's `memoize(&a)`).
    // Cost: O(1): a tag probe, then one atomic load for a `Sub`.
    pub(super) fn current_routine_receiver(&mut self, receiver_idx: usize) {
        if self.stack[receiver_idx].is_sub_value()
            && let Some(current) = Self::routine_current_view(&self.stack[receiver_idx])
        {
            self.stack[receiver_idx] = current;
        }
    }

    /// The `CallMethod` body for a method name that is already resolved:
    /// a constant for `CallMethod` itself, the run-time spelling for
    /// `CallMethodDynamic` (which owns only the name resolution, #9454).
    /// Stack: `[.., target, args...]`.
    pub(super) fn exec_call_method_named_op(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        // A grammar rule another thread declared is a method here too.
        self.sync_world_tokens();
        let name = self.perl_as_raku_name(name, modifier_idx, arity);
        let quoted = name.quoted;
        if modifier_idx.is_none()
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
        {
            self.pun_memoized_parametric_receiver(receiver_idx, name.sym);
            self.current_routine_receiver(receiver_idx);
        }
        // ADR-0067's subscript-receiver producer: when the receiver on the stack
        // is already a container (`IndexInvocantRef` put it there), arm slice
        // 3b's arrival channel around this dispatch so a callee that binds its
        // invocant raw writes through the *element*. The receiver is
        // decontainerized inside the impl either way, so a callee that does not
        // bind raw sees exactly what it sees today.
        //
        // The pre-gate is spelled out here rather than left to the callee so a
        // program that declares no raw-invocant method never even resolves the
        // method name: this runs on every `CallMethod` in the program.
        // A modified call (`.?m`, `.+m`, ...) keeps the program-wide gate, since
        // the name it dispatches is the modifier's rewrite of this one.
        let raw_possible = if modifier_idx.is_some() {
            crate::runtime::raw_invocant::any_raw_invocant_method_possible()
        } else {
            crate::runtime::raw_invocant::raw_invocant_method_possible_for(name.sym)
        };
        let armed_raw_invocant = if raw_possible
            && let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1)
        {
            self.arm_raw_invocant_arrival_from_receiver(
                receiver_idx,
                receiver_idx + 1,
                &Self::rewrite_method_name_cow(
                    name.raw,
                    modifier_idx.map(|idx| Self::const_str(code, idx)),
                ),
            )
        } else {
            false
        };
        let result =
            self.exec_call_method_op_impl(code, name, arity, modifier_idx, quoted, arg_sources_idx);
        self.disarm_raw_invocant_arrival(armed_raw_invocant);
        // The pending arg-source names/slots are scoped to THIS dispatch: a
        // callee signature bind consumes them, but a native/builtin dispatch
        // never binds and would leave them behind. A later bind with no
        // interleaving call opcode (e.g. the next chunk call of a Rust-driven
        // `.map` loop) would then re-resolve its sigilless params from the
        // leftover names against stale env keys (S32-hash/multislice-6e.t:
        // `-> \k, \v { Pair.new(k,v) }` repeated the first chunk). Clear on
        // every exit, mirroring the CallFunc/CallOnCodeVar set-then-clear pair.
        self.set_pending_call_arg_sources(None);
        self.pending_call_arg_source_slots.clear();
        result
    }

    /// A method that reports the RECEIVER'S OWN TYPE IDENTITY, and so must never
    /// be delegated to a builtin subclass's backing storage.
    ///
    /// The `is Array`/`is List` delegation hands every non-user method to the
    /// instance's `__mutsu_array_storage`, which is a plain `Array`. That is
    /// right for the Positional protocol and for rendering (raku: `R.new(1,2).raku`
    /// really is `[1, 2]`, and `.Str` really is `1 2`), but wrong for anything
    /// that answers *what the receiver is*: `R.new.^name` must be `R`, not
    /// `Array`, and `.WHAT`/`.WHICH`/`.isa(R)`/`.does(R)`/`.^parents` all
    /// followed it into the storage. The Associative twin never had the problem
    /// because it delegates through a curated allowlist
    /// (`is_hash_storage_method`), which simply omits these; this is the same
    /// rule stated as an exclusion, since the Array side deliberately delegates
    /// by default.
    ///
    /// Every `^`-prefixed name is a `HOW` meta-method (`^name`, `^mro`,
    /// `^parents`, `^methods`, `^attributes`, ...) and therefore describes the
    /// type by construction.
    pub(crate) fn is_type_identity_method(method: &str) -> bool {
        method.starts_with('^')
            || matches!(
                method,
                // Type identity.
                "WHAT" | "WHICH" | "isa" | "does"
                // `Mu.self` answers the invocant itself; delegating it handed an
                // `is Array` instance's backing storage out instead, so
                // `$a.self[1] = 1` stored into a detached copy (#9168).
                | "self"
                // Object construction: `self.new(...)` inside a subclass method
                // (and the `bless`/`BUILD` protocol it redispatches through)
                // builds an instance of the CLASS. Delegating it to the backing
                // `Array` built one of those instead -- `t/array-subclass-vector.t`
                // died with "bless can only be called on a class or instance".
                // `clone` belongs here for the same reason: raku's
                // `R.new(1,2).clone.^name` is `R`, not `Array`.
                    | "new"
                    | "bless"
                    | "clone"
                    | "CREATE"
                    | "BUILD"
                    | "BUILDALL"
                    | "TWEAK"
                // `Array` declares no key protocol: an `is Array` instance's
                // `.AT-KEY` / `.EXISTS-KEY` is `Any`'s, which names the
                // receiver's own type (`Type MyA does not support associative
                // indexing.`), not the storage's (#19942).
                    | "AT-KEY"
                    | "EXISTS-KEY"
            )
    }

    /// Whether `method` on `target` must be answered by an `is Array`/`is List`
    /// subclass instance's backing `__mutsu_array_storage` rather than by the
    /// instance itself.
    ///
    /// The three dispatch entries that can receive such a receiver — the
    /// `CallMethod` opcode, `CallMethodDynamic` (a runtime method name), and the
    /// interpreter's own `call_method_with_values` — each used to decide this
    /// for themselves, or not at all, so the same call answered differently
    /// depending on how its name was spelled.
    pub(crate) fn delegates_to_array_storage(&mut self, target: &Value, method: &str) -> bool {
        if Self::is_type_identity_method(method) {
            return false;
        }
        let ValueView::Instance {
            class_name,
            attributes,
            ..
        } = target.view()
        else {
            return false;
        };
        if !attributes.contains_key(crate::symbol::wk::array_storage()) {
            return false;
        }
        let cn = class_name.as_str();
        !self.has_user_method(cn, method)
            && self
                .mro_readonly(cn)
                .iter()
                .any(|n| Self::is_positional_base(n))
    }

    /// True for the methods raku defines in terms of `.iterator`, so an
    /// `is Array`/`is List` subclass's `iterator` OVERRIDE decides their answer
    /// rather than the backing storage.
    ///
    /// Measured against rakudo with `class SortedArray is Array { method
    /// iterator() { self.sort.iterator } }` over `3,2,1,4`: `map`, `grep`,
    /// `list`, `Seq`, `eager`, `flat`, `raku` and `gist` all come back sorted,
    /// while the index-and-length methods answer from the reified storage and
    /// are deliberately NOT listed here -- `.List`, `.Array`, `.join`,
    /// `.reverse`, `.head`, `.sum`, `.elems` and `[0]` all stay unsorted.
    pub(crate) fn consumes_receiver_iterator(method: &str) -> bool {
        matches!(
            method,
            "map" | "grep" | "list" | "Seq" | "eager" | "flat" | "raku" | "gist"
        )
    }

    /// The value an `is Array`/`is List` subclass instance presents to
    /// [`Self::consumes_receiver_iterator`] methods: the elements its own
    /// `iterator` override yields, or `None` when it has no override (then the
    /// plain backing-storage delegation is right).
    pub(crate) fn positional_subclass_iteration_source(
        &mut self,
        target: &Value,
        method: &str,
    ) -> Option<Result<Value, RuntimeError>> {
        if !Self::consumes_receiver_iterator(method) {
            return None;
        }
        let ValueView::Instance { class_name, .. } = target.view() else {
            return None;
        };
        if !self.has_user_method(class_name.as_str(), "iterator") {
            return None;
        }
        Some(
            self.drive_user_iterator_items(target)
                .map(Value::real_array),
        )
    }

    fn exec_call_method_op_impl(
        &mut self,
        code: &CompiledCode,
        name: MethodName<'_>,
        arity: u32,
        modifier_idx: Option<u32>,
        quoted: bool,
        arg_sources_idx: Option<u32>,
    ) -> Result<(), RuntimeError> {
        crate::vm::vm_stats::record_method_dispatch();
        let receiver_class = match self.stack.last().map(Value::view) {
            Some(ValueView::Instance { class_name, .. }) => Some(class_name),
            _ => None,
        };
        if let Some(result) =
            self.try_early_accessor_lane(name.sym, arity, modifier_idx, quoted, arg_sources_idx)
        {
            let value = result?;
            // A plain read the accessor lane can replay for this site
            // (`vm_method_site_ic`): the lane is filled from this answer.
            if let Some(class_name) = receiver_class
                && self.caches.method_site_ic_site.is_some()
            {
                self.install_method_site_ic(
                    class_name,
                    name.sym,
                    0,
                    super::vm_method_site_ic::MethodSiteIcAction::Accessor(None),
                );
            }
            self.stack.push(value);
            return Ok(());
        }
        // `.parse` / `.subparse` on a grammar (`vm_grammar_parse_site`).
        if let Some(result) = self.try_grammar_parse_site(
            code,
            name.raw,
            arity,
            modifier_idx,
            quoted,
            arg_sources_idx,
        ) {
            return result;
        }
        // A recorded argument-less `.?name` miss (#17987). Only while no
        // accessor-ref marker is pending: this dispatch would consume it.
        if !self.accessor_ref_pending
            && self.try_maybe_call_miss_lane(code, name.sym, arity, modifier_idx)
        {
            return Ok(());
        }
        // A call `Nil` absorbs (`vm_nil_absorb_lane`).
        if self.try_nil_absorb_lane(name, arity, modifier_idx, quoted, arg_sources_idx)? {
            return Ok(());
        }
        // `.Str` on a plain Str / Int (`vm_str_coercion_lane`).
        if let Some(result) =
            self.try_str_coercion_lane(name.sym, arity, modifier_idx, quoted, None)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // ADR-15829: an unquoted `.WHAT` / `.HOW` on a plain value or type
        // object is answered without the probe chain below. Ahead of the
        // accessor-ref marker take, which the lane requires to be unset.
        if modifier_idx.is_none()
            && let Some(result) =
                self.try_pseudo_method_lane(name.raw, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // A reading metamethod of a plain `Attribute` (`vm_attribute_meta_lane`).
        if let Some(result) = self.try_attribute_meta_lane(
            code,
            name.raw,
            name.sym,
            arity,
            modifier_idx.is_none() && !quoted,
            arg_sources_idx,
        ) {
            self.stack.push(result?);
            return Ok(());
        }
        // `Mu.take` on a user-class instance (`vm_take_method_lane`).
        if let Some(result) =
            self.try_take_method_lane(name.raw, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `.^name` on an ordinary user class (#17552).
        if let Some(result) =
            self.try_caret_name_lane(code, name.raw, arity, modifier_idx, quoted, arg_sources_idx)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `.^can(NAME)` on an ordinary user class (#17552).
        if let Some(result) = self.try_caret_can_lane(code, name.raw, arity, modifier_idx, quoted) {
            self.stack.push(result?);
            return Ok(());
        }
        // `.^m` on a class with a user metaclass that declares `m`.
        if let Some(result) = self.try_custom_how_caret_lane(
            code,
            name.raw,
            arity,
            modifier_idx,
            quoted,
            arg_sources_idx,
        ) {
            self.stack.push(result?);
            return Ok(());
        }
        let _region = crate::profile::enter(crate::profile::Region::MethodDispatch);
        // Consume (and unconditionally clear) the accessor-ref marker: it is
        // emitted immediately before this opcode and scoped to this one dispatch.
        let want_ref = std::mem::take(&mut self.accessor_ref_pending);
        let decoded_sources = self.decode_arg_sources(code, arg_sources_idx);
        let method_raw = name.raw;
        let modifier = modifier_idx.map(|idx| Self::const_str(code, idx));
        let method_cow = Self::rewrite_method_name_cow(method_raw, modifier);
        let method = &*method_cow;
        // Interned once per call: the unmodified (borrowed) name comes from the
        // per-chunk constant-symbol table, so the hot path pays no re-intern.
        let method_sym = match &method_cow {
            std::borrow::Cow::Borrowed(_) => name.sym,
            std::borrow::Cow::Owned(m) => crate::symbol::Symbol::intern(m),
        };
        let arity = arity as usize;
        if self.stack.len() < arity + 1 {
            return Err(RuntimeError::new(
                "Interpreter stack underflow in CallMethod",
            ));
        }
        let start = self.stack.len() - arity;
        let raw_args: Vec<Value> = self.stack.drain(start..).collect();
        // ADR-0054 S3: spread only the positions the caller wrote as `|EXPR`
        // -- decided by call-site syntax, not by a value merely evaluating to
        // a Slip (`.method(@a.Slip)` stays one argument).
        let (args, arg_sources) =
            Self::spread_call_args_by_syntax(code, raw_args, arg_sources_idx, decoded_sources);
        let mut args = Self::hllize_call_args(args);
        let bind_source = arg_sources
            .as_ref()
            .and_then(|sources| sources.get(1))
            .and_then(|source| source.as_deref())
            .filter(|source| !source.contains('\0'))
            .map(str::to_string);
        self.set_pending_call_arg_sources(arg_sources);
        let target = self.stack.pop().ok_or_else(|| {
            RuntimeError::new("Interpreter stack underflow in CallMethod target".to_string())
        })?;
        let target = self.mixin_lazy_inner(&target, method).unwrap_or(target);
        self.prepare_attribute_set_value_arg(code, &target, method_sym, &mut args);
        // Reify/consume a deferred Seq (ADR-0034 §2.3) — including an
        // `IO::Handle.lines`/`.words` source (formerly the separate
        // `LazyIoLines` special case). Introspection must not consume the
        // underlying handle: asking for its type is side-effect free.
        // `.flat` on a gather flattens it as it is pulled (ADR-11678).
        if let Some(result) = self.gather_flat_method(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "gather-flat");
            self.stack.push(result);
            return Ok(());
        }
        if let Some(slip) = self.lazy_slip_coercion(&target, method, args.len())? {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "lazy-slip");
            self.stack.push(slip);
            return Ok(());
        }
        let target = Self::lazy_slip_receiver(target, method);
        let target = Self::shaped_iteration_receiver(target, method);
        if let Some(n) = Self::unread_seq_elems(&target, method, &args) {
            self.stack.push(n);
            return Ok(());
        }
        if let Some(found) = self.first_over_map_grep_seq(&target, method, &args)? {
            self.stack.push(found);
            return Ok(());
        }
        let target = match self.take_seq_prefix(&target, method, &args)? {
            Some(prefix) if Self::is_lazy_head_result(&prefix, method, &args) => {
                self.stack.push(prefix);
                return Ok(());
            }
            Some(prefix) => prefix,
            None => target,
        };
        let target = self.consume_seq_for_call(target, method, &mut args, false)?;
        // A plain gather argument of a built-in method is read the way
        // Rakudo's method reads it (ADR-11678 §8.3).
        let mut args = self.method_gather_args(&target, method, args)?;
        self.coerce_assoc_key_arg(&target, method, &mut args)?;
        // A raw `VMArray`/`VMHash` has no methods (ADR-12666).
        if crate::runtime::boot_collection::is_boot_collection_invocant(&target)
            && let Some(result) = Interpreter::vm_collection_method(&target, method)
        {
            self.stack.push(result?);
            return Ok(());
        }
        if let Some(result) = self.iteration_buffer_view_method(&target, method, &args) {
            self.stack.push(result?);
            return Ok(());
        }
        // A `does Sequence` class with its own `iterator`: see
        // `vm_sequence_role_delegate.rs`.
        if let Some(result) = self.try_sequence_role_delegate(&target, method_sym, &args) {
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
            self.stack.push(result?);
            return Ok(());
        }
        // A user `method ^find_method` answers every call on its type
        // (`find_method_intercept`). `.+`/`.*` keep the candidate walk.
        if matches!(modifier, None | Some("?"))
            && let Some(result) = self.try_user_find_method_dispatch(&target, method, &args)
        {
            self.stack.push(result?);
            return Ok(());
        }
        // `Str.^find_method('uc').wrap(...)`: a wrapped method of a built-in
        // class (#11314). O(1) when nothing in the program is wrapped.
        if matches!(modifier, None | Some("?"))
            && self.has_any_wrap_chains()
            && let Some(result) = self.try_builtin_value_method_wrap(&target, method_sym, &args)
        {
            self.stack.push(result?);
            return Ok(());
        }
        if let Some(value) = self.try_pair_value_ref_call(
            &target,
            method_sym,
            want_ref,
            args.len(),
            modifier,
            quoted,
        ) {
            self.stack.push(value);
            return Ok(());
        }
        if method == "message"
            && args.is_empty()
            && let ValueView::Instance { attributes, .. } = target.view()
            && let Some(msg) = attributes.as_map().get("__mutsu_thrown_message")
        {
            self.stack.push(msg.clone());
            return Ok(());
        }
        Self::metarole_render_failure(method, &target)?;
        if method == "raku"
            && crate::builtins::methods_0arg::raku_repr::raku_scalar_itemized(&target)
            && let Some(rendered) = self.raku_repr_with_dispatch(&target)
        {
            self.stack.push(Value::str(rendered));
            return Ok(());
        }
        if method == "package_at_key"
            && args.len() == 1
            && matches!(
                target.view(),
                ValueView::Instance { class_name, .. } if is_stash_class_name(class_name.as_str())
            )
        {
            let result = self.stash_package_at_key(code, &target, &args[0].to_string_value())?;
            self.stack.push(result);
            return Ok(());
        }
        if matches!(method, "BIND-KEY" | "ASSIGN-KEY")
            && args.len() == 2
            && matches!(
                target.view(),
                ValueView::Instance { class_name, .. } if is_stash_class_name(class_name.as_str())
            )
        {
            let key = args[0].to_string_value();
            // `ASSIGN-KEY` stores a value, it does not alias the source variable.
            let source = bind_source.as_deref().filter(|_| method == "BIND-KEY");
            let result = self.bind_stash_key(code, &target, &key, args[1].clone(), source)?;
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "stash-bind-key");
            self.stack.push(result);
            return Ok(());
        }
        // `.VAR` of a first-class element cell must preserve the fact that the
        // cell was reflected. A bare `ContainerRef` is otherwise transparent to
        // dispatch, and returning it unchanged made a later `.WHAT`/`.^name`
        // indistinguishable from an aliased value. Keep the same cell identity
        // in a distinct view value instead.
        if method == "VAR"
            && args.is_empty()
            && let ValueView::ContainerRef(cell) = target.view()
        {
            self.stack.push(Value::container_view(cell.clone()));
            return Ok(());
        }
        // `.of` of a reflected element cell (`($t,)[0].VAR.of`) is the type the
        // cell was declared with, `Mu` for an unconstrained one: the cell's own
        // `of`, not the `of` of the value it holds (#15853).
        if method == "of"
            && args.is_empty()
            && let ValueView::ContainerView(cell) = target.view()
        {
            let of = crate::value::lookup_container_constraint(&cell)
                .unwrap_or_else(|| "Mu".to_string());
            self.stack.push(Value::package(Symbol::intern(&of)));
            return Ok(());
        }
        // `.name` of a reflected cell (`r($q).VAR.name`, a call that returned
        // the caller's container) is the declared name of the variable the cell
        // is the container of, as `.VAR.name` on the variable itself answers
        // (#19967). A cell no declaration named keeps the generic lane.
        if method == "name"
            && args.is_empty()
            && let ValueView::ContainerView(cell) = target.view()
            && let Some(name) = cell.descriptor_name()
        {
            self.stack.push(Value::str(name.resolve()));
            return Ok(());
        }
        // A method invocant that is a first-class element container
        // (`ContainerRef`, e.g. a `.grep` rw alias / `:=`-bound slot extracted via
        // `.head`/`.first`) is transparent to method dispatch — decontainerize it
        // so the method runs on the inner value (Raku container semantics). `.VAR`
        // is the one introspection method that wants the container itself, and
        // `WHAT` / `^name` right after a `.VAR` report the container type (raku:
        // `$obj.attr.VAR.^name` is "Scalar", not the inner value's type).
        //
        // `WHAT` is deliberately NOT in that set: raku decontainerizes it, so a
        // `Scalar`-containered `Int` answers `(Int)`, and only `.VAR.^name`
        // answers `Scalar`. Claiming `Scalar` for a bare `.WHAT` was invisible
        // while `ContainerRef` receivers were rare, but ADR-0036 slice 3 and
        // ADR-0045 slice 4 hand elements out in bulk — `@a.pairs[0].value.WHAT`
        // would have started answering `Scalar` where it answers `Int` today.
        //
        // A raw ContainerRef arriving directly from an lvalue return remains
        // transparent, including for introspection methods. Only the distinct
        // `.VAR` view above reflects its Scalar container identity.
        // ADR-13823: a vivifying method's receiver that is an element location
        // (`@a[2].push`, `%h<k>.ASSIGN-KEY`) is remembered before it is
        // decontainerized, so an `Any:U` row can store the fresh container
        // through it.
        let receiver_cell = (crate::builtins::method_table::vivifies_undefined_receiver(method)
            && matches!(
                target.view(),
                ValueView::ContainerRef(_) | ValueView::HashEntryRef { .. }
            ))
        .then(|| target.clone());
        // The deferred token of a missing element is vivified by
        // `hash_entry_invocant`, which stores without the element's type check;
        // the check a cell store makes belongs here (`my Int @z; @z[0].push(1)`
        // refuses the Array). A typed-container element constraint is handled by
        // the subscript producer, which stores the typed container itself.
        if let Some(cell) = &receiver_cell
            && let Some((ty, sigil)) = cell
                .hash_entry_locate()
                .and_then(|t| t.element_constraint())
            && !ty.starts_with("Array[")
            && !ty.starts_with("Hash[")
            && {
                let current = cell.deref_container();
                match current.view() {
                    ValueView::Nil => true,
                    ValueView::Package(p) => !self.has_user_method(p.as_str(), method),
                    _ => false,
                }
            }
        {
            let fresh = if matches!(method, "ASSIGN-KEY" | "BIND-KEY") {
                Value::hash(crate::value::ValueMap::default())
            } else {
                Value::real_array(Vec::new())
            };
            if !self.type_matches_value(&ty, &fresh) {
                return Err(self.type_check_assignment_failure(sigil, &ty, &fresh));
            }
        }
        // A lazy Match is none of the containers below; its `view()` would
        // materialize it on every method call (#12917).
        let target = if method != "VAR" && !target.is_lazy_match_value() {
            match target.view() {
                // A `.VAR` view answers container metadata as Scalar. Other
                // methods retain ordinary value semantics by reading through the
                // same cell, exactly as a bare ContainerRef does.
                ValueView::ContainerView(_)
                    if args.is_empty() && matches!(method, "WHAT" | "^name") =>
                {
                    target
                }
                // The metamethods of a `.VAR` view describe the `Scalar`
                // container (`$obj.attr.VAR.^mro`, `.VAR.^isa(Scalar)`), as
                // `.WHAT` does above, not the value it holds.
                ValueView::ContainerView(_) if method.starts_with('^') || method == "isa" => {
                    Value::package(Symbol::intern("Scalar"))
                }
                ValueView::ContainerView(_) => target.deref_container(),
                ValueView::ContainerRef(_) => target.deref_container(),
                // A deferred hash-entry token straight off an lvalue return
                // (`sub g() is rw { %h<absent> }; g().defined`) reads as the
                // entry's current value — `Any` while the key does not exist —
                // exactly like the `:=`-bound spelling does through `GetLocal`.
                //
                // The push family is the exception for a MISSING entry: Raku's
                // `Any:U` autovivification stores a fresh Array into the entry
                // (`sub f($k) is rw { %h{$k} }; f('x').push: 5` leaves
                // `%h = x => [5]`), so the token is written through first.
                ValueView::HashEntryRef { .. } => Self::hash_entry_invocant(method, &target),
                // ADR-0040 slice 1: a reference-pushed element
                // (`@a.push(@b)`; `@a[0]` is `$`-itemized around a shared
                // `ContainerRef` alias, i.e. `Scalar(ContainerRef(cell))`)
                // is transparent to MOST method dispatch the same way a bare
                // `ContainerRef` is — `@a[0].elems` must see `@b`'s live
                // element count, not treat the wrapper as one item. But
                // unlike the bare-`ContainerRef` case above, the itemization
                // itself lives ONLY in this outer `Scalar` — stripping it
                // before a renderer (`raku`/`gist`/`perl`) runs would lose
                // the very `$` the wrapper exists to produce, so those three
                // keep the Scalar wrapper intact (mirrors the `VAR`
                // exception above).
                ValueView::Scalar(inner)
                    if inner.is_container_ref() && !matches!(method, "raku" | "gist") =>
                {
                    inner.deref_container()
                }
                // Scalar itemization must not hide a Range's methods.  Keep it
                // visible to renderers, which deliberately show itemization.
                ValueView::Scalar(inner)
                    if matches!(method, "ACCEPTS" | "combinations" | "int-bounds")
                        && inner.is_range() =>
                {
                    inner.clone()
                }
                // An itemized lazy sequence (`$seq.item`) answers through the
                // lazy step like the bare one.
                ValueView::Scalar(_)
                    if let Some(inner) =
                        crate::builtins::method_table::lazy_pull::itemized_lazy_receiver(
                            &target, method,
                        ) =>
                {
                    inner
                }
                _ => target,
            }
        } else {
            target
        };
        // ADR-0040 §9.2: a renderer resolves its receiver's `Proxy` elements
        // before rendering, because Rakudo renders a container by calling
        // `.gist`/`.Str`/`.raku` on each element and a method call deconts its
        // invocant. The interpreter-entry twin of this guard lives in
        // `call_method_with_values_inner`; both are needed for the same reason
        // `delegates_to_array_storage` is duplicated — a `.gist` spelled as a
        // literal method call never reaches the interpreter entry.
        //
        // The name test comes first and is a `matches!` over a `&str`, so the
        // element scan only runs for a call that is about to walk every element
        // anyway.
        let target = Self::gist_receiver(method, target);
        let target = if Self::renders_receiver_elements(method) && Self::holds_nested_proxy(&target)
        {
            loan_env!(self, resolve_proxies_in_value(&target))?
        } else {
            target
        };
        // `.hash` / `.Hash` on a bare positional list (`(Int, 1).hash`, and the
        // `%(...)` literal, which compiles to `MakeArray(...).hash`) builds a
        // plain Hash from the flattened elements. A bare type-object key
        // stringifies to "" with the Rakudo "uninitialized value in string
        // context" warning; the native `.hash` fast path cannot warn (no
        // interpreter), so route list invocants through the interpreter-aware
        // builder here. Set/Bag/Mix/Instance/type-object invocants keep their
        // native `.hash` semantics.
        if matches!(method, "hash" | "Hash")
            && args.is_empty()
            && modifier.is_none()
            && matches!(
                target.view(),
                ValueView::Array(..) | ValueView::Seq(_) | ValueView::Slip(_)
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "hash-on-list");
            let items: Vec<Value> = match target.view() {
                ValueView::Array(items, _) => items.iter().cloned().collect(),
                ValueView::Seq(items) => items.iter().cloned().collect(),
                ValueView::Slip(items) => items.iter().cloned().collect(),
                _ => unreachable!(),
            };
            let result = self.build_hash_from_items_warning(items)?;
            self.stack.push(result);
            return Ok(());
        }
        // `Pair.freeze` on a non-variable receiver (e.g. `Pair.new(...).freeze`,
        // or a `.freeze.foo` chain): decontainerize the value, mark it read-only,
        // and return it (`Value::freeze_pair`, which works on the Pair object).
        if method == "freeze"
            && args.is_empty()
            && matches!(
                target.view(),
                ValueView::Pair(..) | ValueView::ValuePair(..)
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "pair-freeze");
            self.stack.push(target.freeze_pair());
            return Ok(());
        }
        // `proto method` body dispatch (see try_proto_method_body).
        if let Some(result) = self.try_proto_method_body(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "proto");
            let v = result?;
            // Drain captured-outer writeback recorded by the dispatched multi
            // candidate body (e.g. `multi method l(%t,*@l){ $r ~= '%'; ... }`
            // mutating a caller lexical `$r`). The proto path short-circuits
            // before the normal CallMethod tail, so without this the candidate's
            // by-name write reaches env but never refreshes the caller slot. The
            // pending lists are empty in default builds (the snapshot is gated on
            // cell_boxing_active), so this is a no-op there.
            self.apply_pending_rw_writeback(code);
            self.stack.push(v);
            return Ok(());
        }
        // `Exception.Str`/`.gist` delegate to `self.message` (raku semantics) when
        // `message` is a user *method* rather than an attribute. See
        // `try_exception_str_via_user_message`.
        if let Some(out) = self.try_exception_str_via_user_message(&target, method, &args)? {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "exception-str-message",
            );
            self.stack.push(out);
            return Ok(());
        }
        // .return method: triggers a return from the enclosing sub with the invocant
        // as the return value. Does NOT auto-thread over junctions.
        if method == "return" && args.is_empty() {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "return");
            let mut err = RuntimeError::new("return");
            err.return_value = Some(target);
            err.set_from_method_return();
            return Err(err);
        }
        // A `:D:`-invocant built-in method on a type object (`X::NYI.throw`,
        // `IO::Path.e`) is X::Parameter::InvalidConcreteness, not "no such method".
        if let Some(err) = self.type_object_concreteness_error(method, &args, &target) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "io-path-concreteness",
            );
            return Err(err);
        }
        // Autovivify a typed array element when a mutating array method is called
        // on its (undefined) type object, e.g. `my Array of Int @x; @x[0].push(3)`
        // reads `@x[0]` as the `Array[Int]` type object — pushing builds a fresh
        // typed `Array[Int]` whose elements are type-checked (so a later
        // `@x[0].push('foo')` still dies), and the result is written back to the slot.
        if matches!(method, "push" | "append" | "unshift" | "prepend")
            && target.is_package_value()
            && let ValueView::Package(type_name) = target.view()
            && let Some(result) = self.autoviv_typed_array_push(type_name.as_str(), &args)?
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "autoviv-typed-array",
            );
            self.stack.push(result);
            return Ok(());
        }
        // Fast path: 0-arg attribute accessor on Instance (e.g. $obj.x). This is
        // a pure read that touches no env, so it runs safely under a scoped
        // overlay env (the common `$.attr` read inside a scoped method body) --
        // hence the `flatten_scoped_env` below is placed *after* it, so an
        // accessor read does not collapse the caller's scoped overlay.
        if let Some(val) = self.try_fast_accessor_read(
            &target,
            method_sym,
            &args,
            modifier_idx.is_some(),
            quoted,
            want_ref,
        ) {
            // Pure attribute read: touches no env (see comment above), so it does
            // not dirty the caller's locals (Slice 6.3 — removes the per-accessor
            // env->locals pull that dominated method-heavy code like bench-class).
            crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "accessor");
            self.stack.push(val?);
            return Ok(());
        }
        // A `.wrap`ped accessor declines the fast path above (its wrappers must
        // run); when a container was asked for, run the chain with the
        // container request carried to its terminal accessor.
        if want_ref
            && args.is_empty()
            && let Some(result) = self.try_wrapped_accessor_container(&target, method)
        {
            self.stack.push(result?);
            return Ok(());
        }
        if let Some(result) = self.try_gather_seq_bool_method(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "gather-seq-bool");
            self.stack.push(result);
            return Ok(());
        }
        // `.so` / `.not` on a value whose type defines a user `Bool` method must
        // dispatch through that method (Mu.so / Mu.not are defined in terms of
        // .Bool) rather than the native truthiness fast path, which is unaware of
        // user-defined Bool. A type that defines `.so` / `.not` itself is left to
        // full dispatch.
        if matches!(method, "so" | "not") && args.is_empty() {
            let user_bool_owner = match target.view() {
                ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                ValueView::Package(name) => Some(name.resolve()),
                _ => None,
            };
            if let Some(cn) = user_bool_owner
                && loan_env!(self, resolve_method_with_owner(&cn, "Bool", &[]))?.is_some()
                && loan_env!(self, resolve_method_with_owner(&cn, method, &[]))?.is_none()
            {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethod",
                    "so-not-user-bool",
                );
                let t = self.eval_truthy(&target);
                self.stack
                    .push(Value::truth(if method == "not" { !t } else { t }));
                return Ok(());
            }
        }
        // A pure native method on an immutable scalar receiver touches no env,
        // so -- like the accessor read above -- it is answered before the
        // flatten below. This is the `CallMethodMut` gate (#7554) applied to the
        // plain opcode: `(...).sqrt` inside a method body is a `CallMethod`, and
        // it was paying a whole-scope env clone per call (#7563). See
        // `try_env_pure_scalar_native_dispatch` for why nothing between here and
        // the native probe needs the flat view for such a receiver.
        if let Some(result) = self.try_env_pure_scalar_native_dispatch(
            "callmethod",
            &target,
            method,
            method_sym,
            &args,
            modifier,
            quoted,
        ) {
            self.stack.push(result?);
            // The tail this early return replaces: `mark_dirty` is false for a
            // pure dispatch (its body is empty anyway) and `hyper_race_wrap` is
            // not yet set, so the drain is all that is left of it.
            self.drain_and_reconcile_after_cached_call(code);
            return Ok(());
        }
        // Full method dispatch runs on the frame's env as it is, scoped or not:
        // a closure built from it captures up to its frame root
        // (`layered_capture`), and the callee chains its own frame over it
        // (#12882).
        // A junction's own methods are `Junction`'s rows (ADR-11276 §9.151).
        if let Some(result) = self.junction_own_method(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "junction-row");
            self.stack.push(result?);
            return Ok(());
        }
        // Junction auto-threading: thread method calls over junction values
        if target.is_junction_value()
            && let ValueView::Junction { kind, values } = target.view()
            && Interpreter::junction_invocant_autothreads(method)
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "junction-invocant");
            let mut results = Vec::new();
            // Accumulate EVERY eigenstate's by-name caller write (see the matching
            // CallMethodMut junction path for the full rationale).
            for v in values.iter() {
                let r = if let Some(threaded) =
                    self.maybe_autothread_method_args(v, method, &args)?
                {
                    threaded
                } else if let Some(nr) = self.try_native_method(v, method_sym, &args) {
                    nr?
                } else {
                    self.try_compiled_method_or_interpret_sym(v.clone(), method_sym, args.clone())?
                };
                results.push(r);
                let pending: Vec<String> = self
                    .pending_rw_writeback_sources
                    .drain(..)
                    .chain(
                        self.pending_caller_var_writeback
                            .drain()
                            .map(|sym| sym.resolve()),
                    )
                    .collect();
                for name in pending {
                    self.record_caller_var_writeback(&name);
                }
            }
            let junction_result = Value::junction(kind, results);
            self.stack.push(junction_result);
            // Slice F (env<->locals coherence): see the matching CallMethodMut
            // junction path. An invocant junction threading a user method that
            // mutates a captured-outer / `our` variable accumulates into env, but
            // only the last eigenstate's pending writeback reaches the caller's
            // slots; drain the accumulated writeback into the caller's local slots
            // (env already holds every eigenstate's value).
            self.apply_pending_caller_var_writeback(code);
            return Ok(());
        }

        // `Any.map` takes a Junction as one item instead of threading its
        // invocant over each eigenstate.
        if method == "map" && matches!(target.view(), ValueView::Junction { .. }) {
            if let Some(result) = self.maybe_autothread_method_args(&target, method, &args)? {
                self.stack.push(result);
                self.drain_and_reconcile_after_cached_call(code);
                return Ok(());
            }
            let result = self.dispatch_map_method(target.clone(), args.clone())?;
            self.stack.push(result);
            self.drain_and_reconcile_after_cached_call(code);
            return Ok(());
        }

        // Junction auto-threading for method arguments:
        // If any method arg is a Junction, auto-thread over it.
        if let Some(result) = self.maybe_autothread_method_args(&target, method, &args)? {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "junction-args");
            self.stack.push(result);
            return Ok(());
        }

        // Deprecation.report — return the accumulated deprecation report
        if method == "report"
            && matches!(target.view(), ValueView::Package(name) if name == crate::sym!("Deprecation"))
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "deprecation-report",
            );
            let result = match crate::runtime::deprecation::take_report() {
                Some(report) => Value::str(report),
                None => Value::NIL,
            };
            self.stack.push(result);
            // Reads/clears global deprecation state, not env: no mark.
            return Ok(());
        }

        // `Lock.protect` / `Lock::Async.protect` require a defined invocant and a
        // single Callable block. Calling on the *type object* (`Lock.protect: …`)
        // or passing a non-Callable (`.protect: %()`) matches no candidate and
        // must throw X::Multi::NoMatch, not X::Method::NotFound (roast
        // .../multi-no-match.t).
        if method == "protect" {
            let is_lock_type_object = matches!(target.view(), ValueView::Package(name)
                if crate::sym_in!(name, "Lock" | "Lock::Async" | "Lock::Soft"));
            let is_lock_instance_bad_arg = matches!(target.view(),
                ValueView::Instance { class_name, .. }
                if crate::sym_in!(class_name, "Lock" | "Lock::Async" | "Lock::Soft"))
                && (args.len() != 1
                    || !matches!(args[0].view(), ValueView::Sub(..) | ValueView::WeakSub(..)));
            if is_lock_type_object || is_lock_instance_bad_arg {
                crate::vm::vm_stats::record_dispatch_entry_intercept(
                    "callmethod",
                    "lock-protect-nomatch",
                );
                return Err(
                    crate::runtime::methods_signature_errors::builtin_method_no_match(
                        &target, "protect", &args,
                    ),
                );
            }
        }
        // Fast path for Lock::Async.protect — execute block inline in current Interpreter
        if method == "protect"
            && args.len() == 1
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && (class_name == crate::sym!("Lock::Async") || class_name == crate::sym!("Lock"))
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "lock-protect");
            let lock_id = match attributes.as_map().get("lock-id").map(Value::view) {
                Some(ValueView::Int(id)) if id > 0 => id as u64,
                _ => {
                    return Err(RuntimeError::new(
                        "Lock.protect called on Lock without lock-id",
                    ));
                }
            };
            let lock = crate::runtime::native_methods::lock_runtime_by_id(lock_id)
                .ok_or_else(|| RuntimeError::new("Lock.protect could not find lock state"))?;
            let me = crate::runtime::native_methods::current_thread_id();
            crate::runtime::native_methods::acquire_lock(&lock, me)?;
            // Entering the critical section: pull the latest value of any
            // shared scalar a previous holder committed inside its own
            // critical section (mirrors Semaphore.acquire).
            self.enter_critical_section();
            let code_val = args.into_iter().next().unwrap_or(Value::NIL);
            let result = match self.try_exec_simple_shared_protect_block(code, &code_val)? {
                Some(value) => Ok(value),
                None => self.exec_protect_block_inline(code, &code_val),
            };
            self.leave_critical_section();
            let _ = crate::runtime::native_methods::release_lock(&lock, me);
            self.stack.push(result?);
            return Ok(());
        }

        // `Lock::Async.protect-or-queue-on-recursion` /
        // `.with-lock-hidden-from-recursion-check`: the recursion-aware
        // siblings of `.protect`. See `runtime::lock_async_recursion`.
        if matches!(
            method,
            "protect-or-queue-on-recursion" | "with-lock-hidden-from-recursion-check"
        ) && args.len() == 1
            && let ValueView::Instance {
                class_name,
                attributes,
                ..
            } = target.view()
            && class_name == crate::sym!("Lock::Async")
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "lock-async-recursion",
            );
            let lock_id = match attributes.as_map().get("lock-id").map(Value::view) {
                Some(ValueView::Int(id)) if id > 0 => id as u64,
                _ => {
                    return Err(RuntimeError::new(format!(
                        "Lock::Async.{method} called on a Lock without lock-id"
                    )));
                }
            };
            let code_val = args.into_iter().next().unwrap_or(Value::NIL);
            let result = if method == "protect-or-queue-on-recursion" {
                self.exec_lock_protect_or_queue_on_recursion(lock_id, code_val)?
            } else {
                self.exec_lock_with_lock_hidden_from_recursion_check(lock_id, code_val)?
            };
            self.stack.push(result);
            return Ok(());
        }

        // A declaration of the program that takes the call from the built-in
        // row (a user method or accessor, a role mixed in, an `augment`, a
        // quoted pseudo-method the class overrides) sends it to the
        // interpreter's resolution: the one shadow query (ADR-11276 §2.3).
        // `VAR` is never a built-in row.
        let mut skip_native =
            method == "VAR" || self.user_shadows_builtin(&target, method_sym, &args, quoted)?;
        // Tag-probed from here on where a lazy Match receiver would otherwise
        // reach a `view()` that materializes it (#12917).
        let is_junction_target = !target.is_lazy_match_value()
            && match target.view() {
                ValueView::Junction { .. } => true,
                ValueView::Scalar(inner) => matches!(inner.view(), ValueView::Junction { .. }),
                _ => false,
            };
        if matches!(method, "gist" | "raku") && is_junction_target {
            skip_native = true;
        }
        if !skip_native
            && matches!(method, "AT-KEY" | "keys" | "values")
            && !target.is_lazy_match_value()
            && matches!(target.view(), ValueView::Instance { class_name, .. } if is_stash_class_name(class_name.as_str()))
        {
            skip_native = true;
        }
        if !skip_native
            && crate::builtins::method_table::carried_state_owners_of(&target).is_some_and(
                |owners| {
                    // `Proc::Async`'s rows answer through the interpreter's owner
                    // lookup (ADR-11276 §9.128); the cascades must not.
                    owners.iter().any(|owner| {
                        crate::builtins::method_table::owner_declares(owner, Symbol::intern(method))
                    })
                },
            )
        {
            skip_native = true;
        }
        if !skip_native
            && crate::runtime::nqp_ops_list::is_iteration_buffer(&target)
            && matches!(
                method,
                "elems"
                    | "AT-POS"
                    | "BIND-POS"
                    | "push"
                    | "unshift"
                    | "List"
                    | "Slip"
                    | "Seq"
                    | "iterator"
                    | "append"
                    | "prepend"
                    | "clear"
            )
        {
            skip_native = true;
        }
        if quoted
            && skip_native
            && matches!(
                method,
                "DEFINITE" | "WHAT" | "WHO" | "HOW" | "WHY" | "WHICH" | "WHERE" | "VAR"
            )
        {
            self.dispatch.skip_pseudo_method_native = Some(method.to_string());
        }
        // Auto-FETCH Proxy containers for reads, including `.WHAT`: type
        // introspection describes the fetched value, not the Proxy container.
        // Skip auto-FETCH for Proxy subclass attribute access and decontainerized proxies
        let target = if !target.is_lazy_match_value()
            && let ValueView::Proxy {
                subclass,
                decontainerized,
                ..
            } = target.view()
            && !decontainerized
            && !matches!(
                method,
                "VAR" | "WHICH" | "WHERE" | "HOW" | "WHY" | "REPR" | "DEFINITE"
            ) {
            let has_subclass_attr = if let Some((_, attrs)) = subclass {
                attrs.as_map().contains_key(method)
            } else {
                false
            };
            if has_subclass_attr {
                target
            } else {
                let mut fetched = self.auto_fetch_proxy(&target)?;
                // What the Proxy FETCHed may itself hold Proxy elements (an
                // array built with `@bound[$n++] := proxy`): a renderer reads
                // them through their containers.
                if crate::runtime::Interpreter::renders_receiver_elements(method)
                    && crate::runtime::Interpreter::holds_nested_proxy(&fetched)
                {
                    // A Proxy hands its value back itemized (`$[..]`).
                    fetched = Value::scalar(self.resolve_proxies_in_value(&fetched)?);
                }
                // The shadow query above saw the Proxy, not the value it
                // holds: a user method of the fetched value's class (a
                // `Blob`-doing class's own `Str`) takes the call from the
                // built-in row exactly as it does without the Proxy.
                if !skip_native {
                    skip_native = self.user_shadows_builtin(&fetched, method_sym, &args, quoted)?;
                }
                fetched
            }
        } else {
            target
        };
        // An `Array` with a lazy tail reads its elements through its lazy
        // view, and answers identity questions itself (ADR-19760 §6).
        let receiver = target.clone();
        let target = self.lazy_tail_mut_receiver(target, method, &args)?;
        // A lazy receiver's pull answers first: the placeholders of
        // `gist`/`Str`/`raku`, `cache`, `values`, and the refusals of the
        // counting methods (the lazy step, ADR-13891).
        if !target.is_lazy_match_value()
            && let ValueView::LazyList(ll) = target.view()
            && let Some(answer) = self.lazy_receiver_pull(
                Self::lazy_step_receiver(&receiver, &target),
                &ll,
                method,
                &args,
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "lazy-pull");
            self.stack.push(answer?);
            return Ok(());
        }
        if let Some(answer) = self.lazy_pipe_truth_answer(&target, method, &args)? {
            self.stack.push(answer);
            return Ok(());
        }
        // Force gather-sourced LazyList before method dispatch for methods that need
        // element access. This must happen before the native method fast path, because
        // builtins don't have access to the interpreter for forcing.
        // Non-gather LazyLists (e.g. from infinite ranges) are NOT forced here — they
        // go through builtins which may return Failure for methods like .elems.
        // Exception: .List and .values on coroutine-equipped gathers preserve laziness.
        // A streaming method (`skip`, `rotor`, `pairs`, ...) on a receiver
        // that may not end: a lazy stage over it instead of forcing the
        // (possibly infinite) source (ADR-13891 §4).
        if let Some(stage) = self.lazy_stream(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "lazy-stream");
            self.stack.push(stage);
            return Ok(());
        }
        let target = if !target.is_lazy_match_value()
            && let ValueView::LazyList(ll) = target.view()
            && Self::lazy_lane_reifies(&ll, &target, method)
        {
            let saved_env = self.env().clone();
            // `.head(n)` only needs the first `n` elements: pull them lazily so
            // an infinite gather does not hang.
            let items = match Self::gather_head_bound(method, &args) {
                Some(n) => self.force_lazy_list_vm_n(&ll, n)?,
                // A strict force of an infinite list (lazy pipeline / infinite
                // sequence / closure spec) cannot terminate: raise
                // X::Cannot::Lazy with this method's name. A finite pipe (gather/
                // finite source) is forceable, so it falls through to the force.
                None if (ll.lazy_pipe.is_some() || ll.is_infinite_spec())
                    && !ll.pipe_bottoms_out_finite() =>
                {
                    return Err(RuntimeError::cannot_lazy(method));
                }
                None => self.force_lazy_list_vm(&ll)?,
            };
            // Restoring the pre-force env undoes captured-variable corruption
            // from gather coroutine forcing. A lazy map/grep pipeline runs its
            // callback via `vm_call_on_value` in this Interpreter, so its side effects on
            // enclosing variables are legitimate and must persist.
            if !matches!(method, "elems" | "hyper" | "race") && ll.lazy_pipe.is_none() {
                *self.env_mut() = saved_env;
            }
            ll.reified_value(items)
        } else {
            target
        };
        // .hyper/.race with named arguments (batch, degree): validated and
        // remembered for `.configuration` (ADR-11276 §9.137).
        if matches!(method, "hyper" | "race") && !args.is_empty() {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "hyper-race-config");
            let result = self.hyperize_with_config(&target, method, &args)?;
            self.stack.push(result);
            // Pure value wrap (no env write): no env_dirty mark needed.
            return Ok(());
        }
        // HyperSeq/RaceSeq: the methods they declare are their rows
        // (ADR-11276 §9.137); every other method reads the sequence as its
        // `List`, below.
        if let Some(owners) = crate::builtins::method_table::hyper_seq_owners_of(&target)
            && let Some(result) =
                crate::builtins::method_table::invoke_owner(self, owners, method, &args, || {
                    target.clone()
                })
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "hyperseq-row");
            self.stack.push(result?);
            return Ok(());
        }
        // An Iterator protocol row uses the common native entry before the
        // general method path. The row check avoids moving unrelated methods.
        if modifier_idx.is_none()
            && !skip_native
            && Self::native_iterator_row_available(&target, method_sym, &args)
            && let Some(result) = self.try_native_method(&target, method_sym, &args)
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "iterator-row");
            self.stack.push(result?);
            return Ok(());
        }
        // Convert HyperSeq/RaceSeq to List for method dispatch
        let target = if target.is_lazy_match_value() {
            target
        } else {
            match target.view() {
                ValueView::HyperSeq(items) | ValueView::RaceSeq(items)
                    if !crate::builtins::method_table::hyper_seq_answers_as_itself(method) =>
                {
                    Value::array_with_kind(
                        crate::value::Value::array_arc(items.to_vec()),
                        crate::value::ArrayKind::List,
                    )
                }
                _ => target,
            }
        };
        // Regex.Bool / Regex.so: smartmatch against $_ (needs runtime context)
        if let Some(result) = self.try_regex_bool_method(&target, method, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "regex-bool-topic");
            self.stack.push(result);
            return Ok(());
        }
        // .WHO on pseudo-package Package values: build the stash in the Interpreter
        // where we have access to locals (which the interpreter doesn't have).
        if method == "WHO"
            && args.is_empty()
            && matches!(target.view(), ValueView::Package(name) if Self::is_pseudo_package_bare(name.as_str()))
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "who-pseudo-package",
            );
            if let ValueView::Package(pkg_name) = target.view() {
                let stash = self.build_pseudo_stash(code, pkg_name.as_str());
                self.stack.push(stash);
            }
            return Ok(());
        }
        // `.print(arg)` / `.say(arg)` / `.put(arg)` / `.note(arg)` on a Failure
        // invocant: the default Mu candidates for these routines take only a
        // slurpy named hash (`(Mu: *%_)`), so a positional argument fails to
        // resolve and Raku throws X::Multi::NoMatch (rather than exploding the
        // Failure). IO::Handle / user classes override these with a positional
        // signature and are dispatched normally before reaching this point.
        if let Some(err) = Self::failure_print_no_match(method, &target, &args) {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "failure-print-nomatch",
            );
            return Err(err);
        }
        // A `Failure`'s own methods, and the throw of an unhandled one
        // (`failure_calls.rs`).
        if modifier.is_none()
            && let Some(result) = self.failure_own_method(&target, method, &args)
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "failure-own");
            self.stack.push(result?);
            return Ok(());
        }
        // Pseudo-methods (WHAT, WHICH, etc.) cannot be used with .* or .+
        if matches!(modifier, Some("*") | Some("+"))
            && matches!(
                method,
                "WHAT" | "WHICH" | "WHERE" | "HOW" | "WHY" | "WHO" | "DEFINITE" | "VAR"
            )
        {
            crate::vm::vm_stats::record_dispatch_entry_intercept(
                "callmethod",
                "modifier-pseudo-error",
            );
            return Err(RuntimeError::new(format!(
                "Cannot use .{} on a non-identifier method call",
                modifier.unwrap()
            )));
        }
        // For .* and .+ modifiers, skip the single-dispatch call and go
        // directly to the all-methods-in-MRO path to avoid double execution.
        match modifier {
            Some("+") => {
                crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "modifier-plus");
                let vals =
                    self.call_method_all_with_fallback(&target, method, &args, skip_native)?;
                self.stack.push(Value::array(vals));
            }
            Some("*") => {
                crate::vm::vm_stats::record_dispatch_entry_intercept("callmethod", "modifier-star");
                match self.call_method_all_with_fallback(&target, method, &args, skip_native) {
                    Ok(vals) => self.stack.push(Value::array(vals)),
                    Err(e) if Self::is_method_not_found_error(&e) => {
                        self.stack.push(Value::array(vec![]))
                    }
                    Err(e) => return Err(e),
                }
            }
            _ => {
                // The class an argument-less `.?` miss is recorded for
                // (`vm_maybe_call_miss_lane`).
                let miss_class = (modifier == Some("?") && args.is_empty())
                    .then(|| Self::maybe_miss_class(&target))
                    .flatten();
                // Array-subclass instance delegation: when the Instance's class
                // inherits from Array, delegate non-mutating Array methods to the
                // backing __mutsu_array_storage attribute. A lazy Match has no
                // such storage, and viewing it would force its materialization
                // (`MatchNode::force_attrs`) on every method call on `$/`.
                if !target.is_lazy_match_value()
                    && let ValueView::Instance {
                        class_name,
                        attributes,
                        ..
                    } = target.view()
                {
                    let cn = class_name.as_str();
                    if !self.has_user_method(cn, method)
                        && !Self::is_type_identity_method(method)
                        && attributes.contains_key(crate::symbol::wk::array_storage())
                        && self
                            .mro_readonly(cn)
                            .iter()
                            .any(|n| Self::is_positional_base(n))
                    {
                        // A subclass that overrides `iterator` decides every
                        // method raku defines through the Iterable protocol, so
                        // those delegate to what the override yields rather
                        // than to the raw storage (the interpreter-entry twin
                        // in `methods_call_dispatch.rs` does the same).
                        let iteration_source =
                            self.positional_subclass_iteration_source(&target, method);
                        let raw_storage = iteration_source.is_none();
                        let storage = match iteration_source {
                            Some(source) => source?,
                            None => attributes
                                .as_map()
                                .get(crate::symbol::wk::array_storage())
                                .cloned()
                                .unwrap_or(Value::real_array(Vec::new())),
                        };
                        // The element producers hand out the backing array's own
                        // element containers, as for a plain `Array` (#19736).
                        if raw_storage
                            && let Some(produced) = self.try_positional_subclass_element_producer(
                                cn, &storage, method, &args,
                            )?
                        {
                            self.stack.push(produced);
                            return Ok(());
                        }
                        let storage = if raw_storage {
                            self.positional_subclass_list_source(cn, &storage, method)
                                .unwrap_or(storage)
                        } else {
                            storage
                        };
                        // For mutating methods, delegate and return the result
                        // (the actual mutation is handled in the mut path)
                        if !skip_native
                            && let Some(native_result) =
                                self.try_native_method(&storage, method_sym, &args)
                        {
                            // Native method on the by-value backing storage is
                            // env-pure: no env_dirty mark needed.
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "native",
                            );
                            self.stack.push(native_result?);
                            return Ok(());
                        }
                        let result = self.try_compiled_method_or_interpret_sym(
                            storage,
                            method_sym,
                            args.clone(),
                        );
                        if let Ok(val) = result {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "user",
                            );
                            self.stack.push(val);
                            return Ok(());
                        }
                        // Fall through to normal dispatch if delegation failed
                    }
                }
                // Scalar-native-backed instance delegation (`class CM is Str
                // {}; CM('x')`): the scalar twin of the Array-subclass
                // delegation just above, for a class that inherits a
                // built-in Str/Int/Num/Rat/FatRat/Complex/Bool rather than a
                // container. See `types::native_backed_class`.
                if let Some(result) = self.try_native_backing_delegate(&target, method, &args) {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // Hash-subclass instance delegation (non-mut path): the
                // Associative twin of the Array-subclass delegation just
                // above. See `vm_hash_subclass_delegate.rs`.
                if !skip_native
                    && let Some(result) = self.try_hash_storage_delegate(&target, method_sym, &args)
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // The QuantHash twin — see `vm_baggy_subclass_delegate.rs`.
                if !skip_native
                    && let Some(result) =
                        self.try_baggy_storage_delegate(&target, method_sym, &args)
                {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                    self.stack.push(result?);
                    return Ok(());
                }
                // Nil method fallback: in Raku, calling most methods on Nil returns Nil.
                // Certain mutating methods throw exceptions.
                // This must be in the Interpreter path (not the interpreter's call_method_with_values)
                // to avoid affecting internal dispatch (e.g. max :by comparators).
                //
                // The method categories below are mirrored by `nil_absorbs_method`,
                // which lets the hyper-method path (`».foo`) reach the same
                // Nil-absorbing verdict without duplicating this dispatch.
                if target.is_nil() {
                    // `Nil`'s own methods are its rows (`nil_own.rs`).
                    if let Some(result) = Self::nil_own_row(self, method, &args) {
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "callmethod",
                            "nil-own-row",
                        );
                        self.stack.push(result?);
                        return Ok(());
                    }
                    if let Some(err) = Self::nil_refused_call(method, &args) {
                        return Err(err);
                    }
                    // The warn-and-resume coercions `Nil` inherits from `Cool`
                    // live in `nil_predispatch_verdict`, shared with the
                    // named-receiver opcode (`exec_call_method_mut_op_impl`)
                    // so `my $v := Nil; $v.Num` reaches the same verdict.
                    match nil_predispatch_verdict(method, &args) {
                        Some(NilPredispatchVerdict::Error(err)) => {
                            crate::vm::vm_stats::record_dispatch_entry_intercept(
                                "callmethod",
                                "nil-predispatch",
                            );
                            return Err(err);
                        }
                        Some(NilPredispatchVerdict::Warn { message, resume }) => {
                            crate::vm::vm_stats::record_dispatch_entry_intercept(
                                "callmethod",
                                "nil-predispatch",
                            );
                            let resumed = self.raise_resumable_warning(&message, resume)?;
                            self.stack.push(resumed);
                            return Ok(());
                        }
                        None => {}
                    }
                    if !skip_native && nil_dispatch_absorbs(method, &args) {
                        // Nil-absorbing method returns Nil and touches no env.
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "callmethod",
                            "nil-absorb",
                        );
                        self.stack.push(Value::NIL);
                        return Ok(());
                    }
                }
                // If we have a pending Proxy subclass attribute reference and this
                // is a mutating array method, delegate to the shared storage mutator
                // so the mutation is visible through the Proxy subclass.
                if !target.is_lazy_match_value()
                    && matches!(target.view(), ValueView::Array(..))
                    && self
                        .types
                        .pending_proxy_subclass_attr
                        .as_ref()
                        .is_some_and(|(_, _, addr)| *addr == Self::proxy_attr_array_addr(&target))
                    && crate::builtins::method_table::names_a_mut_row(
                        Symbol::intern(method),
                        args.len(),
                    )
                    && let Some((attrs_ref, attr_name, _)) =
                        self.types.pending_proxy_subclass_attr.take()
                {
                    crate::vm::vm_stats::record_dispatch_entry_intercept(
                        "callmethod",
                        "proxy-subclass-mutate",
                    );
                    let result =
                        self.proxy_subclass_array_mutate(&attrs_ref, &attr_name, method, &args)?;
                    self.stack.push(result);
                    return Ok(());
                }
                // A receiver-mutating built-in method on an invocant with no
                // simple variable name to write back through, e.g.
                // `$obj.bag.add('x')` or `@bags[0].remove('x')`, answered from
                // its row (ADR-11276 §9.23; `BagHash.add`/`remove` and the QuantHash
                // mutators so far: `$obj.q.grab`, `@sets[0].unset('x')`).
                // Container identity (§3): the row writes through the
                // receiver's SHARED backing node, so the holder observes it.
                if crate::builtins::method_table::mut_owners_of(&target).is_some()
                    || crate::builtins::method_table::mut_type_object_owners(&target).is_some()
                {
                    self.dispatch.method_dispatch_pure = false;
                    let mut detached = target.descalarize().clone();
                    let undefined_element = matches!(detached.view(), ValueView::Nil)
                        || matches!(detached.view(), ValueView::Package(p) if {
                            let p = p.resolve();
                            p == "Any" || p == "Mu" || p.starts_with("Array[") || p.starts_with("Hash[")
                        });
                    // A vivifying call on an undefined value that came from no
                    // variable and no element location (`f().push(1)`, a
                    // read-only accessor's value) has nowhere to keep the
                    // container it would create.
                    if undefined_element
                        && receiver_cell.is_none()
                        && modifier.is_none()
                        && crate::builtins::method_table::vivifies_undefined_receiver(method)
                    {
                        let type_name = match detached.view() {
                            ValueView::Package(p) => p.resolve().to_string(),
                            _ => "Any".to_string(),
                        };
                        return Err(RuntimeError::assignment_ro_type_object(&type_name));
                    }
                    let mut place = match &receiver_cell {
                        Some(cell) if undefined_element => {
                            crate::builtins::method_table::ReceiverPlace::cell(cell, &detached)
                        }
                        _ => crate::builtins::method_table::ReceiverPlace::detached(&mut detached),
                    };
                    if let Some(result) = crate::builtins::method_table::invoke_mut(
                        self, &mut place, method_sym, &args,
                    ) {
                        crate::vm::vm_stats::record_dispatch_entry_intercept(
                            "callmethod",
                            "mut-row",
                        );
                        self.stack.push(result?);
                        return Ok(());
                    }
                }
                // Slice 6.3: assume the dispatch dirties the caller env; only a
                // proven-pure compiled method path clears this (sets it true),
                // letting the opcode tail skip the env_dirty mark + per-call pull.
                self.dispatch.method_dispatch_pure = false;
                let optional_receiver = (modifier == Some("?")).then(|| target.clone());
                let call_result = if !skip_native {
                    // .Slip on arrays with `is default(X)`: fill holes with
                    // the default value instead of leaving Package("Any").
                    if method == "Slip"
                        && args.is_empty()
                        && matches!(target.view(), ValueView::Array(..))
                    {
                        if let Some(def) = self.container_default(&target) {
                            let ValueView::Array(items, ..) = target.view() else {
                                unreachable!()
                            };
                            let converted: Vec<Value> = items
                                .iter()
                                .map(|v| {
                                    if matches!(v.view(), ValueView::Package(name) if name == crate::sym!("Any"))
                                    {
                                        def.clone()
                                    } else {
                                        v.clone()
                                    }
                                })
                                .collect();
                            // Pure array transform: env-pure.
                            self.dispatch.method_dispatch_pure = true;
                            crate::vm::vm_stats::record_dispatch_entry_intercept(
                                "callmethod",
                                "slip-default",
                            );
                            Ok(Value::slip(converted))
                        } else if let Some(native_result) =
                            self.try_native_method(&target, method_sym, &args)
                        {
                            // Native method on a by-value (read) target: env-pure.
                            self.dispatch.method_dispatch_pure = true;
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "native",
                            );
                            native_result
                        } else {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "user",
                            );
                            self.try_compiled_method_or_interpret_sym(target, method_sym, args)
                        }
                    } else if matches!(method, "values" | "kv" | "pairs")
                        && args.is_empty()
                        && !target.is_lazy_match_value()
                        && matches!(target.view(), ValueView::Array(..))
                        && !self.native_lever_a_user_override_sym(&target, method_sym)
                        && let Some(produced) =
                            self.try_element_container_producer(&target, method, &args)?
                    {
                        // A positional view of an Array that is not a named
                        // variable (`$a.list.kv`, `@$a.values`): the receiver
                        // is the very Array, so the view hands out its element
                        // containers exactly as `@a.kv` does (ADR-0045).
                        self.dispatch.method_dispatch_pure = true;
                        crate::vm::vm_stats::record_dispatch_entry_outcome(
                            "callmethod",
                            "element-container-producer",
                        );
                        Ok(produced)
                    } else if let Some(native_result) =
                        self.try_native_method(&target, method_sym, &args)
                    {
                        // Native method on a by-value (read) target: env-pure.
                        self.dispatch.method_dispatch_pure = true;
                        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "native");
                        native_result
                    } else {
                        crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "user");
                        self.try_compiled_method_or_interpret_sym(target, method_sym, args)
                    }
                } else {
                    crate::vm::vm_stats::record_dispatch_entry_outcome("callmethod", "user");
                    self.try_compiled_method_or_interpret_sym(target, method_sym, args)
                };
                // Slice 6.3: mark env dirty only when the dispatch was not a
                // proven-pure compiled method call.
                let mark_dirty = !self.dispatch.method_dispatch_pure;
                match modifier {
                    Some("?") => match call_result {
                        Ok(val) => {
                            self.stack.push(val);
                            if mark_dirty {}
                        }
                        Err(e)
                            if optional_receiver.as_ref().is_some_and(|receiver| {
                                self.optional_call_missed_receiver(&e, method, receiver)
                            }) =>
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "notfound",
                            );
                            if let Some(class) = miss_class {
                                self.note_maybe_call_miss(class, method, method_sym, &e);
                            }
                            self.stack.push(Value::NIL);
                            if mark_dirty {}
                        }
                        Err(e) => return Err(e),
                    },
                    _ => {
                        if let Err(e) = &call_result
                            && Self::is_method_not_found_error(e)
                        {
                            crate::vm::vm_stats::record_dispatch_entry_outcome(
                                "callmethod",
                                "notfound",
                            );
                        }
                        self.stack.push(call_result?);
                        if mark_dirty {}
                    }
                }
                // Slice F: reconcile the caller's local slots from env after a
                // method call that dirtied env, so any captured-outer lexical the
                // call mutated by name (a `submethod BUILD`/`TWEAK` during `.new`,
                // a `.map`/`.grep`/`.sort` block, a `.gist`/`.Str` closure run by
                // `say`/`note`, ...) is coherent without the blanket reverse
                // `sync_locals_from_env` pull. Gated on `env_dirty` — exactly when
                // the barrier would have pulled — so this is byte-identical to the
                // barrier under reverse-sync ON; a pure method call (env not
                // dirtied) pays nothing.
                //
                // Slice 1b: a nested-declared method dispatched through the
                // interpreter (`call_sub_value`) records the captured-outer scalars
                // it changed in `pending_rw_writeback_sources`; drain them straight
                // to the caller's local slots (precise, reverse-sync-independent)
                // before the env_dirty-gated blanket reconcile.
                self.drain_and_reconcile_after_cached_call(code);
            }
        }
        Ok(())
    }
}

/// A method name resolved for dispatch: its spelling and its interned symbol.
/// The static call opcodes build it from their constant (`from_const`, no
/// re-intern); the dynamic ones from the run-time name value, once per call.
#[derive(Clone, Copy)]
pub(super) struct MethodName<'a> {
    pub(super) raw: &'a str,
    pub(super) sym: crate::symbol::Symbol,
    /// Spelled as a string (`."name"()`, or any run-time name), so a MOP
    /// pseudo-method name (`WHAT`, `DEFINITE`, ...) is an ordinary method
    /// rather than a macro.
    pub(super) quoted: bool,
}

impl Interpreter {
    /// `Mu.perl` is `self.raku` (ADR-11276 §9.152): the name a `CallMethod` or
    /// `CallMethodMut` dispatches, read off the receiver below the `arity`
    /// arguments on the stack. A modified call (`.^perl`, `.+perl`) keeps its
    /// name.
    // Cost: O(1) for every name but `perl`; see `Interpreter::perl_as_raku`.
    pub(super) fn perl_as_raku_name<'a>(
        &mut self,
        name: MethodName<'a>,
        modifier_idx: Option<u32>,
        arity: u32,
    ) -> MethodName<'a> {
        if modifier_idx.is_some()
            || (name.sym != crate::symbol::wk::perl() && name.raw != "Mu::perl")
        {
            return name;
        }
        let Some(receiver_idx) = self.stack.len().checked_sub(arity as usize + 1) else {
            return name;
        };
        let receiver = self.stack[receiver_idx].clone();
        let sym = self.perl_as_raku(&receiver, name.sym);
        MethodName {
            raw: sym.as_str(),
            sym,
            quoted: name.quoted,
        }
    }
}

impl<'a> MethodName<'a> {
    #[inline]
    pub(super) fn from_const(code: &'a CompiledCode, idx: u32, quoted: bool) -> Self {
        Self {
            raw: Interpreter::const_str(code, idx),
            sym: code.const_sym(idx),
            quoted,
        }
    }

    /// A method name only known at run time (`$obj."$name"()`); never a
    /// compile-time macro, so it dispatches as a quoted name.
    pub(super) fn dynamic(raw: &'a str) -> Self {
        Self {
            raw,
            sym: crate::symbol::Symbol::intern(raw),
            quoted: true,
        }
    }
}
