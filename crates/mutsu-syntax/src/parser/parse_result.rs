//! Custom parse result types to replace nom dependency.

pub(super) type PResult<'a, T> = Result<(&'a str, T), PError>;

#[derive(Debug, Clone)]
pub struct PError {
    /// Expected-alternative descriptions (without "expected " prefix).
    /// Display joins them as "expected A or B or C".
    ///
    /// `Cow<'static, str>`, not `String`: essentially every one of the 442
    /// construction sites names its alternative with a string literal
    /// (`PError::expected("closing paren")`), and a parse of one ~700-line
    /// module built 525,110 heap copies of those literals -- 28% of every
    /// allocation the process made -- only to drop them again when an
    /// alternative that did match made the error irrelevant (#8830). A parser
    /// that backtracks constructs a failure per rejected alternative, so this
    /// is the one place where the cost of describing an error is paid on the
    /// SUCCESS path.
    pub messages: super::expected_list::Expected,
    pub remaining_len: Option<usize>,
    /// Optional structured exception (e.g., X::Attribute::Regex) to propagate through parsing.
    pub exception: Option<Box<crate::ast::compile_error::CompileError>>,
}

/// Sentinel prefix for fatal (non-recoverable) parse errors.
pub(super) const FATAL_PREFIX: &str = "FATAL:";

/// The diagnosis rakudo gives whenever a block was required and not found —
/// `X::Syntax::Missing` with `what => 'block'`, rendered "Missing block". It
/// covers the opening brace (`if 1; 2`, `sub foo-($x) {}`) and the closing one
/// (`{my $x = 2;`) alike. Spelled in the `"X::Type: text"` convention so the
/// class survives to `$!`
/// (`news/2026-08/parse-error-keeps-its-exception-class.md`), and treated
/// specially by [`PError::typed_convention_message`].
pub const MISSING_BLOCK: &str = "X::Syntax::Missing: Missing block";

/// A closing bracket that nothing at the top level of the unit opened.
pub const UNEXPECTED_CLOSER: &str = "X::Syntax::Confused: Unexpected closing bracket";

/// The diagnosis `check_two_terms_across_lines` (`parser::stmt::modifier`)
/// raises. Shared with `render_parse_error` (#8329): rakudo's `------>`
/// snippet for this specific failure points at the *end of the previous
/// line* (the statement that is actually missing its semicolon), not at the
/// second term that triggered detection -- a position `render_parse_error`
/// has to compute itself from this exact message, since nothing else about a
/// `fatal_at` error distinguishes "echo a different line than the one
/// reported" from the ordinary case.
pub const TWO_TERMS_ACROSS_LINES: &str =
    "Confused. Two terms in a row across lines (missing semicolon or comma?)";

/// What an optional production read: `None` when it does not match here. A
/// compile error inside it (a fatal one) is no mismatch and stays an error.
// Cost: O(1).
pub(super) fn matched<T>(read: Result<T, PError>) -> Result<Option<T>, PError> {
    match read {
        Ok(value) => Ok(Some(value)),
        Err(error) if error.is_fatal() => Err(error),
        Err(_) => Ok(None),
    }
}

impl PError {
    /// Check if this is a fatal (non-recoverable) parse error.
    pub fn is_fatal(&self) -> bool {
        self.messages
            .first()
            .is_some_and(|m| m.starts_with(FATAL_PREFIX))
    }
}

impl PError {
    pub fn expected(what: impl Into<std::borrow::Cow<'static, str>>) -> Self {
        PError {
            messages: super::expected_list::Expected::one(what.into()),
            remaining_len: None,
            exception: None,
        }
    }

    pub fn expected_at(what: impl Into<std::borrow::Cow<'static, str>>, input: &str) -> Self {
        PError {
            messages: super::expected_list::Expected::one(what.into()),
            remaining_len: Some(input.len()),
            exception: None,
        }
    }

    /// Build a PError from a pre-formatted full message (no "expected " prefix added by Display).
    pub fn raw(
        message: impl Into<std::borrow::Cow<'static, str>>,
        remaining_len: Option<usize>,
    ) -> Self {
        PError {
            messages: super::expected_list::Expected::one(message.into()),
            remaining_len,
            exception: None,
        }
    }

    /// [`Self::raw`], plus the `what` attribute rakudo's exception carries.
    ///
    /// The `"X::Type: text"` message convention preserves the *class* but
    /// nothing else, so a `throws-like …, X::UnitScope::Invalid, what => "sub"`
    /// matched the class and then died on `No such method 'what'`, aborting the
    /// file (`roast/S06-other/main-semicolon.t`). Stays SOFT — these sites are
    /// best-error candidates the statement dispatcher may still back out of, so
    /// they must not become fatal.
    pub fn raw_with_what(
        message: String,
        remaining_len: Option<usize>,
        class_name: &str,
        what: &str,
    ) -> Self {
        let text = crate::ast::parse_failure::split_typed_message_convention(&message)
            .map(|(_, t)| t)
            .unwrap_or(message.as_str());
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str_from(text),
        );
        attrs.insert("what", crate::ast::compile_error::ErrAttr::str_from(what));
        let exception = crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern(class_name),
            attrs,
        );
        PError {
            messages: super::expected_list::Expected::one(message.into()),
            remaining_len,
            exception: Some(Box::new(exception)),
        }
    }

    /// Build the SOFT `X::Syntax::InfixInTermPosition` error rakudo raises
    /// when a recognized infix operator token appears where a term was
    /// expected (`my @a = 1, => 2` — `infix` is the operator's literal
    /// spelling, e.g. `"=>"`).
    ///
    /// Deliberately SOFT (unlike [`Self::malformed`]), because term parsing
    /// runs inside many speculative alternatives that must still be free to
    /// abandon a wrong hypothesis. Concretely: `keyword_literal`'s
    /// `BEGIN`/`END`/… phaser-prefix hypothesis calls the term parser on
    /// whatever follows the keyword, so `END => 1` first tries "the `END`
    /// phaser applied to the term `=> 1`" — a hypothesis this function's
    /// caller must be able to reject softly, so the *next* alternative
    /// (`identifier_or_call`, reading plain `END` as a bareword) still gets a
    /// chance to build the correct `BareWord("END") => 1` Pair. A fatal error
    /// here would abort that fallback outright
    /// (`news/2026-08/infix-in-term-position-diagnosis.md`).
    ///
    /// The message follows the `"X::Type: text"` convention so
    /// [`Self::typed_convention_message`] still promotes this diagnosis over
    /// the generic "Confused." fallback once every alternative — including
    /// the correct one — has actually failed.
    pub fn infix_in_term_position(op: &str, input: &str) -> Self {
        let text = format!("Preceding context expects a term, but found infix {op} instead.");
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert("infix", crate::ast::compile_error::ErrAttr::str_from(op));
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str_from(&text),
        );
        let exception = crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Syntax::InfixInTermPosition"),
            attrs,
        );
        PError {
            messages: super::expected_list::Expected::one(
                format!("X::Syntax::InfixInTermPosition: {text}").into(),
            ),
            remaining_len: Some(input.len()),
            exception: Some(Box::new(exception)),
        }
    }

    /// [`PError::infix_in_term_position`] where no other reading is left.
    // Cost: O(1).
    pub fn fatal_infix_in_term_position(op: &str, input: &str) -> Self {
        let soft = Self::infix_in_term_position(op, input);
        let message = soft.messages.first().map_or("", |message| &**message);
        PError {
            messages: super::expected_list::Expected::one(
                format!("{FATAL_PREFIX}{message}").into(),
            ),
            ..soft
        }
    }

    /// Build a fatal (non-recoverable) parse error.
    /// Fatal errors are not swallowed by the statement dispatcher.
    pub fn fatal(message: String) -> Self {
        PError {
            messages: super::expected_list::Expected::one(
                format!("{}{}", FATAL_PREFIX, message).into(),
            ),
            remaining_len: None,
            exception: None,
        }
    }

    /// Build a fatal parse error carrying the failure position (`input` is the
    /// unconsumed rest at the error site), so `parse_program` can report the
    /// source line/column like it does for recoverable errors.
    pub fn fatal_at(message: String, input: &str) -> Self {
        PError {
            messages: super::expected_list::Expected::one(
                format!("{}{}", FATAL_PREFIX, message).into(),
            ),
            remaining_len: Some(input.len()),
            exception: None,
        }
    }

    /// The error reported `bytes` before the place it was made for.
    // Cost: O(1).
    pub fn starting_earlier(mut self, bytes: usize) -> Self {
        self.remaining_len = self.remaining_len.map(|remaining| remaining + bytes);
        self
    }

    /// Build a fatal parse error with a structured exception.
    pub fn fatal_with_exception(
        message: String,
        exception: Box<crate::ast::compile_error::CompileError>,
    ) -> Self {
        PError {
            messages: super::expected_list::Expected::one(
                format!("{}{}", FATAL_PREFIX, message).into(),
            ),
            remaining_len: None,
            exception: Some(exception),
        }
    }

    /// This typed refusal as one alternative that failed at `input`, for a site
    /// where another reading of the text may still parse.
    // Cost: O(n), n = length of the message.
    pub fn softened(mut self, input: &str) -> Self {
        let class = self.exception.as_ref().map(|e| e.class_name().to_string());
        let first = self.messages.first().map_or("", |message| &**message);
        let text = first.strip_prefix(FATAL_PREFIX).unwrap_or(first);
        let message = class.map_or(text.to_string(), |class| format!("{class}: {text}"));
        self.messages = super::expected_list::Expected::one(message.into());
        self.remaining_len = Some(input.len());
        self
    }

    /// Whether this error is a diagnosis (`X::Syntax::Missing: ...`), not a
    /// description of what could have followed.
    // Cost: O(1).
    pub fn names_exception(&self) -> bool {
        self.messages
            .first()
            .is_some_and(|message| message.starts_with("X::") || message.starts_with("Confused."))
    }

    /// This error as the diagnosis, where no other reading can succeed.
    // Cost: O(n), n = length of the message.
    pub fn hardened(mut self) -> Self {
        if !self.is_fatal() {
            let first = self.messages.first().map_or("", |message| &**message);
            let message = format!("{FATAL_PREFIX}{first}");
            self.messages = super::expected_list::Expected::one(message.into());
        }
        self
    }

    /// This error at `input`, the unconsumed rest there, unless it already has a
    /// position. A soft error is left as it is.
    // Cost: O(1).
    pub fn or_at(mut self, input: &str) -> Self {
        if self.remaining_len.is_none() && self.is_fatal() {
            self.remaining_len = Some(input.len());
        }
        self
    }

    /// [`PError::fatal_with_exception`] carrying the failure position, the way
    /// [`PError::fatal_at`] does for a plain fatal (`input` is the unconsumed
    /// rest at the error site).
    ///
    /// A structured exception does not otherwise record where it was raised, so
    /// without this the diagnosis renders with no `line`/`column` and no
    /// `------>` echo — and `render_parse_error` also copies the computed
    /// position onto the exception's own attributes, so `$!.line` / `$!.column`
    /// stay unset too.
    pub fn fatal_with_exception_at(
        message: String,
        exception: Box<crate::ast::compile_error::CompileError>,
        input: &str,
    ) -> Self {
        PError {
            messages: super::expected_list::Expected::one(
                format!("{}{}", FATAL_PREFIX, message).into(),
            ),
            remaining_len: Some(input.len()),
            exception: Some(exception),
        }
    }

    /// The fatal `X::Bind` of a `:=` whose left side, which starts at `input`,
    /// names no container (`($a, $b) := …`, `$x + 1 := …`).
    // Cost: O(1).
    pub fn no_bind_target(input: &str) -> Self {
        let message = crate::parser::outer_redecl::NO_BIND_TARGET.to_string();
        let exception = crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Bind"),
            crate::ast::compile_error::ErrAttrs::from([(
                "message".to_string(),
                crate::ast::compile_error::ErrAttr::str(message.clone()),
            )]),
        );
        PError::fatal_with_exception_at(message, Box::new(exception), input)
    }

    /// Build the fatal `X::Syntax::Malformed` rakudo throws when a construct is
    /// recognised but its body cannot be read — `Malformed initializer`,
    /// `Malformed class-qualified postfix call`, ... `what` is both the tail of
    /// the message and the exception's `.what` attribute, which the roast tests
    /// match on.
    ///
    /// These are always *fatal*: the construct's opener is the commit point, so
    /// letting the alternative backtrack only loses the diagnosis to the
    /// parser's generic "Confused." `at` is the text that cannot be read.
    // Cost: O(n), n = length of `what`.
    pub fn malformed(what: &str, at: &str) -> Self {
        let message = format!("X::Syntax::Malformed: Malformed {}", what);
        let mut attrs = crate::ast::compile_error::ErrAttrs::new();
        attrs.insert(
            "message",
            crate::ast::compile_error::ErrAttr::str(format!("Malformed {}", what)),
        );
        attrs.insert(
            "what",
            crate::ast::compile_error::ErrAttr::str(what.to_string()),
        );
        let exception = crate::ast::compile_error::CompileError::make_instance(
            crate::symbol::Symbol::intern("X::Syntax::Malformed"),
            attrs,
        );
        PError::fatal_with_exception_at(message, Box::new(exception), at)
    }

    /// Build the fatal `X::Comp::Group` rakudo throws when one construct draws
    /// *two* complaints: a specific diagnosis plus the fatal one it leads to.
    ///
    /// rakudo's compiler accumulates worries, sorrows and at most one panic, and
    /// only collapses to a single exception when it collected exactly one thing
    /// (a lone panic, or a lone sorrow with no worries). Anything else is an
    /// `X::Comp::Group` — which is why `throws-like 'say', X::Comp::Group` is the
    /// right expectation for a bare `say`: the "Unsupported use of bare say"
    /// advice is a worry and the parse then panics on the missing argument.
    ///
    /// Use this only where rakudo genuinely collects two complaints. A site
    /// reproducing a lone rakudo panic (or a lone sorrow) must keep throwing
    /// that exception directly: `my Int $a of Str` is
    /// `X::Syntax::Variable::ConflictingTypes`, and only the double-`of` form,
    /// which sorrows twice, is a group.
    pub fn comp_group(
        complaint: crate::ast::compile_error::CompileError,
        is_worry: bool,
        panic_message: &str,
        message: String,
    ) -> Self {
        Self::comp_group_with_panic(
            complaint,
            is_worry,
            Self::adhoc_exception(panic_message),
            message,
        )
    }

    /// A fatal `X::Comp::AdHoc`: what rakudo throws for a complaint that has no
    /// class of its own.
    pub fn comp_adhoc(message: String) -> Self {
        let exception = Self::adhoc_exception(&message);
        Self::fatal_with_exception(message, Box::new(exception))
    }

    /// [`Self::comp_adhoc`] with the failure position; `input` is the
    /// unconsumed rest there.
    pub fn comp_adhoc_at(message: String, input: &str) -> Self {
        let exception = Self::adhoc_exception(&message);
        Self::fatal_with_exception_at(message, Box::new(exception), input)
    }

    pub fn adhoc_exception(message: &str) -> crate::ast::compile_error::CompileError {
        use crate::ast::compile_error::{CompileError, ErrAttr};
        let text = || ErrAttr::str(message.to_string());
        CompileError::make_exception(
            "X::Comp::AdHoc",
            &[("message", text()), ("payload", text())],
        )
    }

    /// [`Self::comp_group`] for a panic that has a more specific class than
    /// `X::Comp::AdHoc` — rakudo raises `X::Comp::FailGoal` when it ran off the
    /// end of the input looking for a closing delimiter, and carries the goal it
    /// was after.
    pub fn comp_group_with_panic(
        complaint: crate::ast::compile_error::CompileError,
        is_worry: bool,
        panic: crate::ast::compile_error::CompileError,
        message: String,
    ) -> Self {
        let (sorrows, worries) = if is_worry {
            (Vec::new(), vec![complaint])
        } else {
            (vec![complaint], Vec::new())
        };
        let group = crate::ast::compile_error::CompileError::make_comp_group(
            message.clone(),
            Some(panic),
            sorrows,
            worries,
        );
        Self::fatal_with_exception(message, Box::new(group))
    }

    /// Build the fatal `X::Obsolete` parse error for a Perl 5 construct.
    ///
    /// `old` names the construct and `replacement` the Raku spelling; rakudo
    /// renders both into the message *and* exposes them as `.old`/`.replacement`,
    /// which `throws-like 'qr/a/', X::Obsolete, old => …, replacement => …`
    /// reads. Every obsolete-syntax rejection goes through here so none of them
    /// arrives as a bare message with no attributes to match on.
    pub fn obsolete(old: &str, replacement: &str) -> Self {
        Self::from_typed(crate::ast::compile_error::CompileError::obsolete(
            old,
            replacement,
        ))
    }

    /// Turn a typed [`CompileError`](crate::ast::compile_error::CompileError)
    /// into a fatal parse error that keeps it.
    ///
    /// The constructors in `src/ast/compile_error_typed.rs` are the one place
    /// a given `X::` class's attributes and message are spelled out, for the
    /// parser and the runtime alike, so the two cannot drift apart.
    pub fn from_typed(err: crate::ast::compile_error::CompileError) -> Self {
        Self::fatal_with_exception(err.message(), Box::new(err))
    }

    /// A fatal parse error from an error the frontend's lowering reported,
    /// keeping its exception object. Transitional: the frontend reports
    /// runtime errors until it moves with the parser (ADR-21905 D5).
    pub fn from_runtime(err: impl Into<crate::ast::parse_failure::ParseFailure>) -> Self {
        let err = err.into();
        let message = err.message.to_string();
        match err.exception {
            Some(exception) => Self::fatal_with_exception(message, exception),
            None => Self::fatal(message),
        }
    }

    /// [`Self::obsolete`] that also records the failure position (`input` is the
    /// unconsumed rest at the error site), like [`Self::fatal_at`].
    pub fn obsolete_at(old: &str, replacement: &str, input: &str) -> Self {
        let mut err = Self::obsolete(old, replacement);
        err.remaining_len = Some(input.len());
        err
    }

    /// The first alternative written in the `"X::Type: text"` convention, if
    /// any. Such a message is a *diagnosis* — the parser recognised the
    /// construct and knows which Raku exception class rejects it — so a caller
    /// that would otherwise flatten this error into a generic "expected …"
    /// description should propagate it instead. Losing it downgrades the
    /// exception to `X::Syntax::Confused`.
    ///
    /// [`MISSING_BLOCK`] is special-cased twice over, because "a block was
    /// required here" is the weakest diagnosis the parser has — a block is an
    /// alternative almost everywhere:
    ///
    /// * any *other* named class describes the construct better and wins;
    /// * on its own it counts only when the block was the *primary* expectation
    ///   at this position, i.e. the first alternative. `say 1 ]` fails with a
    ///   hundred alternatives of which "block" is merely one, and rakudo calls
    ///   that `X::Syntax::Confused`, not `X::Syntax::Missing`.
    pub fn typed_convention_message(&self) -> Option<&str> {
        fn typed(m: &str) -> Option<&str> {
            crate::ast::parse_failure::split_typed_message_convention(m).map(|_| m)
        }
        self.messages
            .iter()
            .filter(|m| m.as_ref() != MISSING_BLOCK)
            .find_map(|m| typed(m))
            .or_else(|| {
                self.messages
                    .first()
                    .filter(|m| m.as_ref() == MISSING_BLOCK)
                    .map(|m| m.as_ref())
            })
    }

    /// Get the formatted message string (used by tests).
    #[cfg(test)]
    pub fn message(&self) -> String {
        format!("{}", self)
    }

    /// The error of parsing `part` on its own, placed in `whole`, the longer
    /// text `part` is a slice of: what follows `part` there is unconsumed too.
    /// A `part` that is no slice of it (the text of a heredoc) gives no place.
    // Cost: O(1).
    pub fn within(mut self, whole: &str, part: &str) -> Self {
        let whole_end = whole.as_ptr() as usize + whole.len();
        let part_end = part.as_ptr() as usize + part.len();
        if part.as_ptr() < whole.as_ptr() || part_end > whole_end {
            self.remaining_len = None;
        }
        if let Some(remaining) = &mut self.remaining_len {
            *remaining += whole_end.saturating_sub(part_end);
        }
        self
    }

    pub fn consumed_from(&self, total_len: usize) -> Option<usize> {
        self.remaining_len
            .map(|remaining| total_len.saturating_sub(remaining.min(total_len)))
    }
}

pub(super) fn error_score(err: &PError, input_len: usize) -> usize {
    err.consumed_from(input_len).unwrap_or(0)
}

fn strip_expected_prefix(s: &str) -> &str {
    s.strip_prefix("expected ").unwrap_or(s)
}

/// Merge a context description with existing message parts.
/// `context` may optionally have an "expected " prefix (which is stripped).
///
/// A **fatal** error is returned verbatim. Its message is a diagnosis, not one
/// alternative among many, and [`PError::is_fatal`] only inspects the first
/// message — pushing a context description in front of it would both bury the
/// diagnosis inside an "expected A or B or FATAL:…" list and silently demote
/// the error to a recoverable one, so the enclosing alternation would go on to
/// try other productions and report something unrelated.
pub(super) fn merge_expected_messages(
    context: impl Into<std::borrow::Cow<'static, str>>,
    existing: &[std::borrow::Cow<'static, str>],
) -> super::expected_list::Expected {
    if existing
        .first()
        .is_some_and(|m| m.starts_with(FATAL_PREFIX))
    {
        return existing.iter().cloned().collect();
    }
    // A `&'static str` context (which is what all but three call sites pass)
    // keeps borrowing after the prefix strip and the trim, because a subslice
    // of a `'static` str is itself `'static` -- so the merged message copies
    // nothing, exactly as `PError::expected` no longer does. Only a context
    // built with `format!` owns, and only that case can allocate here.
    let key: std::borrow::Cow<'static, str> = match context.into() {
        std::borrow::Cow::Borrowed(s) => {
            std::borrow::Cow::Borrowed(strip_expected_prefix(s).trim())
        }
        std::borrow::Cow::Owned(s) => {
            let stripped = strip_expected_prefix(&s).trim();
            if stripped.len() == s.len() {
                std::borrow::Cow::Owned(s)
            } else {
                std::borrow::Cow::Owned(stripped.to_string())
            }
        }
    };
    let mut result = super::expected_list::Expected::with_capacity(1 + existing.len());
    if !key.is_empty() {
        result.push(key);
    }
    for msg in existing {
        if !result.iter().any(|p| p == msg) {
            result.push(msg.clone());
        }
    }
    result
}

/// The best error of an ordered choice: the alternative that consumed the
/// most input wins, and the alternatives that tie with it add their expected
/// descriptions, each once, in the order they were tried.
///
/// The descriptions of a tie are only merged when the error is reported
/// ([`BestError::into_error`]). An ordered choice that ends up matching (the
/// common case) drops the collected errors unread, so merging them as they
/// arrive, a scan of the list per failed alternative, was paid on the success
/// path of every term and statement.
#[derive(Default)]
pub(super) struct BestError {
    /// The score of the winning error and the error itself.
    best: Option<(usize, PError)>,
    /// The description lists of the later alternatives that tie with `best`,
    /// in order, each moved in whole and none yet deduplicated: an ordered
    /// choice that ends up matching never reads them, so `offer` copies no
    /// description (#19807).
    tied: Vec<super::expected_list::Expected>,
}

impl BestError {
    /// Offer the error of a failed alternative over an input of `input_len` bytes.
    // Cost: O(1) plus the candidate's score.
    pub(super) fn offer(&mut self, candidate: PError, input_len: usize) {
        let candidate_score = error_score(&candidate, input_len);
        match &self.best {
            Some((best_score, _)) if candidate_score < *best_score => {}
            Some((best_score, _)) if candidate_score == *best_score => {
                if !candidate.messages.is_empty() {
                    self.tied.push(candidate.messages);
                }
            }
            _ => {
                self.best = Some((candidate_score, candidate));
                self.tied.clear();
            }
        }
    }

    /// The best error, with the descriptions of the alternatives that tie with
    /// it merged in; `None` when no alternative failed.
    // Cost: O(t * m), t = tied descriptions, m = descriptions of the result.
    pub(super) fn into_error(self) -> Option<PError> {
        let (_, mut best) = self.best?;
        for msg in self.tied.into_iter().flatten() {
            if !best.messages.iter().any(|p| p == &msg) {
                best.messages.push(msg);
            }
        }
        Some(best)
    }
}

impl std::fmt::Display for PError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        if self.messages.is_empty() {
            write!(f, "expected parseable input")
        } else if self.is_fatal() {
            // Fatal errors have pre-formatted messages; strip the FATAL: prefix
            let msg = self.messages[0]
                .strip_prefix(FATAL_PREFIX)
                .unwrap_or(&self.messages[0]);
            write!(f, "{}", msg)
        } else {
            write!(f, "expected {}", self.messages.join(" or "))
        }
    }
}

/// Match a literal string tag at the beginning of input.
pub(super) fn parse_tag<'a>(input: &'a str, tag: &'static str) -> PResult<'a, &'a str> {
    if let Some(rest) = input.strip_prefix(tag) {
        Ok((rest, &input[..tag.len()]))
    } else {
        Err(PError::expected_at(tag, input))
    }
}

/// Match a single character at the beginning of input.
pub(super) fn parse_char(input: &str, c: char) -> PResult<'_, char> {
    if input.starts_with(c) {
        Ok((&input[c.len_utf8()..], c))
    } else {
        Err(PError::expected_at(
            super::quoted_char::quoted_char(c),
            input,
        ))
    }
}

/// Consume one or more characters matching the predicate.
pub(super) fn take_while1(input: &str, pred: impl Fn(char) -> bool) -> PResult<'_, &str> {
    let end = input.find(|c: char| !pred(c)).unwrap_or(input.len());
    if end == 0 {
        Err(PError::expected_at(
            "at least one matching character",
            input,
        ))
    } else {
        Ok((&input[end..], &input[..end]))
    }
}

/// Consume zero or more characters matching the predicate. Always succeeds.
pub(super) fn take_while_opt(input: &str, pred: impl Fn(char) -> bool) -> (&str, &str) {
    let end = input.find(|c: char| !pred(c)).unwrap_or(input.len());
    (&input[end..], &input[..end])
}

/// Try to match a single character. Returns the remaining input and Some(c) on success.
pub(super) fn opt_char(input: &str, c: char) -> (&str, Option<char>) {
    if input.starts_with(c) {
        (&input[c.len_utf8()..], Some(c))
    } else {
        (input, None)
    }
}
