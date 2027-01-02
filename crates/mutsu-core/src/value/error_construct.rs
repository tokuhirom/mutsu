//! `RuntimeError` constructors for numeric, range, and assignment errors.
use super::{RuntimeError, Value};
use crate::symbol::Symbol;
use crate::value::ValueMap;
use std::collections::HashMap;

/// How [`RuntimeError::assign_requires_concrete_object`] starts.
const CONCRETE_OBJECT_REFUSAL: &str = "assign requires a concrete object";

impl RuntimeError {
    /// What a blocking wait on the main program's thread raises when it gives
    /// up because a worker's `exit` is waiting to be adopted (ADR-11617,
    /// #13052) and it cannot return a value that would let the caller go on
    /// (a `Lock` it did not get). The interpreter is halted by then, so this
    /// only unwinds; it is never reported.
    pub fn exit_handover_pending() -> Self {
        Self::new("exit pending: a worker thread's exit is being adopted")
    }

    pub fn illegal_on_fixed_dimension_array(operation: &str) -> Self {
        let mut attrs = HashMap::new();
        attrs.insert("operation".to_string(), Value::str(operation.to_string()));
        attrs.insert(
            "message".to_string(),
            Value::str(format!("Cannot {} a fixed-dimension array", operation)),
        );
        let ex = Value::make_instance(crate::sym!("X::IllegalOnFixedDimensionArray"), attrs);
        let mut err = Self::new(format!("Cannot {} a fixed-dimension array", operation));
        err.exception = Some(Box::new(ex));
        err
    }

    pub fn attribute_required(name: &str, why: Option<&str>) -> Self {
        let mut attrs = HashMap::new();
        attrs.insert("name".to_string(), Value::str(name.to_string()));
        // The argument of the trait: `is required` alone is `is required(1)`.
        let why_given = why.map_or(Value::int(1), |why| Value::str(why.to_string()));
        attrs.insert("why".to_string(), why_given);
        // A custom reason (`is required("it is a good idea")`) is woven into the
        // message; a bare `is required` uses the plain form. Matches Rakudo's
        // X::Attribute::Required, including the newline before "but you did...".
        let message = match why {
            Some(reason) => format!(
                "The attribute '{name}' is required because {reason},\nbut you did not provide a value for it."
            ),
            None => format!(
                "The attribute '{name}' is required, but you did not provide a value for it."
            ),
        };
        attrs.insert("message".to_string(), Value::str(message.clone()));
        let ex = Value::make_instance(crate::sym!("X::Attribute::Required"), attrs);
        let mut err = Self::new(message);
        err.exception = Some(Box::new(ex));
        err
    }

    pub fn numeric_divide_by_zero() -> Self {
        Self::numeric_divide_by_zero_with(None)
    }

    pub fn numeric_divide_by_zero_with(numerator: Option<Value>) -> Self {
        Self::numeric_divide_by_zero_full(numerator, None)
    }

    pub fn numeric_divide_by_zero_full(numerator: Option<Value>, using: Option<&str>) -> Self {
        Self::numeric_divide_by_zero_build(numerator, using, None)
    }

    /// The `X::Numeric::DivideByZero` a zero-denominator Rational throws when
    /// it is stringified (`.Str`, `.gist`, `~`, interpolation, `join`, `say`):
    /// Rakudo's `Rational.Str` passes `details => 'when coercing Rational to
    /// Str'`, so the message reads `Attempt to divide 1 by zero when coercing
    /// Rational to Str`.
    pub fn rational_to_str_divide_by_zero(numerator: Value) -> Self {
        Self::numeric_divide_by_zero_build(
            Some(numerator),
            None,
            Some("when coercing Rational to Str"),
        )
    }

    /// What a Rational with a zero denominator dies with when `method` (`Int`,
    /// `floor`) needs its whole part.
    // Cost: O(1).
    pub fn rational_method_divide_by_zero(method: &str) -> Self {
        let details = format!("when calling .{method} on Rational");
        Self::numeric_divide_by_zero_build(None, None, Some(&details))
    }

    /// What `$real.round(0)` dies with. Rakudo rounds `$real / $scale`: a zero
    /// scale makes a zero-denominator Rational whose `.floor` fails, or, as
    /// soon as a `Num` or a `Complex` takes part (`numerator`), a division that
    /// does.
    // Cost: O(n), n = chars of the numerator.
    pub fn round_by_zero(numerator: Option<Value>) -> Self {
        match numerator {
            None => Self::numeric_divide_by_zero_build(
                None,
                None,
                Some("when calling .floor on Rational"),
            ),
            some => Self::numeric_divide_by_zero_build(some, Some("/"), None),
        }
    }

    // Rakudo's message is `"Attempt to divide{" $.numerator" if $.numerator}
    // by zero{" using $.using" if $.using}{" $_" with $.details}"`: a zero
    // numerator (`0/0`, `0 div 0`) is left out of the text but kept as the
    // attribute.
    fn numeric_divide_by_zero_build(
        numerator: Option<Value>,
        using: Option<&str>,
        details: Option<&str>,
    ) -> Self {
        let mut attrs = HashMap::new();
        let mut msg = "Attempt to divide".to_string();
        if let Some(ref n) = numerator
            && n.truthy()
        {
            msg.push_str(&format!(" {} by zero", n.to_string_value()));
        } else {
            msg.push_str(" by zero");
        }
        if let Some(u) = using {
            msg.push_str(&format!(" using {}", u));
            attrs.insert("using".to_string(), Value::str_from(u));
        }
        if let Some(d) = details {
            msg.push_str(&format!(" {}", d));
            attrs.insert("details".to_string(), Value::str_from(d));
        }
        attrs.insert("message".to_string(), Value::str_from(&msg));
        attrs.extend(numerator.map(|n| ("numerator".to_string(), n)));
        // The attributes nothing was given for hold their default.
        for name in ["using", "details", "numerator"] {
            attrs
                .entry(name.to_string())
                .or_insert_with(|| Value::package(crate::sym!("Any")));
        }
        let ex = Value::make_instance(crate::sym!("X::Numeric::DivideByZero"), attrs);
        // Use the descriptive message (not the bare type name) so an uncaught
        // divide-by-zero prints like Rakudo (`Attempt to divide 1 by zero
        // using %`) instead of `X::Numeric::DivideByZero`.
        let mut err = Self::new(msg.to_string());
        err.exception = Some(Box::new(ex));
        err
    }

    /// X::Numeric::Uninitialized — a bare numeric type object (`Int`, `Num`,
    /// `Rat`, ...) used as an operand of an infix numeric operator (`+ - * / % **`,
    /// `== != < > <= >= <=>`). Unlike prefix `+`/`-` (a resumable warning that
    /// coerces to 0), Rakudo's numeric infix multis have no candidate accepting an
    /// undefined operand of a concrete numeric type, so they throw this fatal
    /// exception (not suppressed by `quietly`). The `type` attribute holds the
    /// offending type object; `.message` is the standard "uninitialized value"
    /// wording.
    pub fn numeric_uninitialized(type_name: &str) -> Self {
        let mut attrs = HashMap::new();
        let shown = super::user_facing_type_name(type_name);
        let msg = format!("Use of uninitialized value of type {shown} in numeric context");
        attrs.insert("message".to_string(), Value::str_from(&msg));
        attrs.insert(
            "type".to_string(),
            Value::package(Symbol::intern(type_name)),
        );
        let ex = Value::make_instance(crate::sym!("X::Numeric::Uninitialized"), attrs);
        let mut err = Self::new(msg);
        err.exception = Some(Box::new(ex));
        err
    }

    /// X::NoZeroArgMeaning — the assignment metaop `$x OP= $y` seeds an
    /// undefined `$x` with `OP`'s zero-argument value, but `infix:</>` and
    /// `infix:<%>` have no zero-argument candidate. `name` is the operator's
    /// long name (`infix:</>`), matching Rakudo's `$!name` attribute.
    pub fn no_zero_arg_meaning(op_long_name: &str) -> Self {
        let mut attrs = HashMap::new();
        let msg = format!("No zero-argument meaning for: {op_long_name}");
        attrs.insert("message".to_string(), Value::str_from(&msg));
        attrs.insert("name".to_string(), Value::str_from(op_long_name));
        let ex = Value::make_instance(crate::sym!("X::NoZeroArgMeaning"), attrs);
        let mut err = Self::new(msg);
        err.exception = Some(Box::new(ex));
        err
    }

    /// Create a Failure value wrapping an X::Numeric::DivideByZero exception
    /// for a method call on a zero-denominator Rational (e.g. `.floor`, `.Int`).
    // Cost: O(1).
    pub fn divide_by_zero_failure_for_method(method: &str) -> Value {
        Self::rational_method_divide_by_zero(method).into_new_failure()
    }

    /// Create a Failure value wrapping an X::Numeric::DivideByZero exception.
    /// In Raku, `div` and `%` by zero return a Failure (lazy exception)
    /// instead of throwing immediately.
    // Cost: O(n), n = chars of the numerator.
    pub fn divide_by_zero_failure(numerator: Option<Value>, using: Option<&str>) -> Value {
        Self::numeric_divide_by_zero_build(numerator, using, None).into_new_failure()
    }

    /// The Failure that holds this error's typed exception.
    // Cost: O(1).
    fn into_new_failure(self) -> Value {
        let mut attrs = HashMap::new();
        if let Some(exception) = self.exception {
            attrs.insert("exception".to_string(), *exception);
        }
        crate::value::failure_class::new_failure(attrs)
    }

    /// Split a message written in the `"X::Type: text"` convention into its
    /// class name and text. Hundreds of call sites spell a typed exception that
    /// way in a plain untyped `RuntimeError`; this is what makes the convention
    /// real instead of decorative. A message that is only a class name
    /// (`"X::Match::Bool"`) counts too — its text is the class name, matching
    /// what `typed()` does when no `message` attribute is supplied.
    pub fn split_typed_message_convention(message: &str) -> Option<(&str, &str)> {
        crate::ast::parse_failure::split_typed_message_convention(message)
    }

    /// The class to fall back on when the error carries neither a structured
    /// exception nor the `"X::Type: text"` message convention.
    ///
    /// A bare `die "msg"` produces `X::AdHoc` in Raku, so that is the default.
    /// But an error the parser raised is a *syntax* error, and Raku's catch-all
    /// for one it cannot describe more precisely is `X::Syntax::Confused` —
    /// which is also what mutsu's own message says ("Confused. parse error at
    /// ..."). The decision reads the structured `code` rather than the message
    /// text, so it does not depend on that wording. Sites that raise a more
    /// specific compile-time class (`X::Undeclared::Symbols`,
    /// `X::Comp::WheneverOutOfScope`, ...) already attach a structured
    /// exception and never reach here.
    ///
    /// Both classes IS-A `Exception`, so `isa-ok $!, Exception` still matches.
    fn untyped_exception_class(&self) -> &'static str {
        match self.code() {
            Some(code) if code.is_parse() => "X::Syntax::Confused",
            _ => "X::AdHoc",
        }
    }

    /// The exception object this error presents to `CATCH` / `$!` /
    /// `throws-like`. Prefers a structured exception the error already carries,
    /// then the `"X::Type: text"` message convention, and finally the untyped
    /// fallback class above.
    pub fn exception_value(&self) -> Value {
        self.exception_value_with_backtrace(|| None)
    }

    /// `exception_value`, plus a `backtrace` attribute for an error that only
    /// carries its backtrace as a string (or none at all). A structured
    /// exception normally carries its own, stamped at the throw site; one that
    /// does not — a compile-time diagnosis, which is raised before there is a
    /// runtime stack to capture — is given the supplied one so `.backtrace`
    /// answers a real `Backtrace` instead of the empty-string placeholder.
    ///
    /// `backtrace` is only called when the answer needs one: rendering it
    /// costs the whole captured stack, which an exception that already carries
    /// its own `Backtrace` must not pay (#9172).
    pub fn exception_value_with_backtrace(
        &self,
        backtrace: impl FnOnce() -> Option<Value>,
    ) -> Value {
        if let Some(ex) = self.exception.as_ref() {
            let ex = (**ex).clone();
            if let super::ValueView::Instance { attributes, .. } = ex.view()
                && !attributes.as_map().contains_key(crate::sym!("backtrace"))
                && let Some(bt) = backtrace()
            {
                attributes.insert("backtrace".to_string(), bt);
            }
            return ex;
        }
        let (class_name, text) = Self::split_typed_message_convention(&self.message)
            .unwrap_or((self.untyped_exception_class(), self.message.as_ref()));
        let mut attrs = HashMap::new();
        attrs.insert(
            "message".to_string(),
            Value::str(exception_message_text(class_name, text)),
        );
        // An `X::AdHoc`'s message IS its payload in rakudo; the class declares
        // `$.payload` (#18654), so its accessor reads that slot.
        if class_name == "X::AdHoc" {
            attrs.insert("payload".to_string(), Value::str_from(text));
        }
        // `X::Syntax::Missing`'s message IS `Missing {what}` in rakudo, so the
        // attribute the roast tests match on (`what => 'block'`,
        // `what => '"while" or "until"'`) can be derived from it rather than
        // spelled twice — the same "derive it the way rakudo derives it so the
        // two cannot disagree" rule the typed-attribute pass used. Without it a
        // `throws-like …, X::Syntax::Missing, what => …` matched the class and
        // then died on `No such method 'what'`, aborting the file.
        if class_name == "X::Syntax::Missing"
            && let Some(what) = text.strip_prefix("Missing ")
        {
            attrs.insert("what".to_string(), Value::str_from(what));
        }
        // `X::InvalidCodepoint`'s message IS `Invalid surrogate codepoint {code}`
        // / `Invalid codepoint {code}; ...` in rakudo (same rule as above).
        if class_name == "X::InvalidCodepoint"
            && let Some(rest) = text
                .strip_prefix("Invalid surrogate codepoint ")
                .or_else(|| text.strip_prefix("Invalid codepoint "))
            && let Some(code) = rest
                .split(|c: char| !c.is_ascii_digit())
                .next()
                .and_then(|d| d.parse::<i64>().ok())
        {
            attrs.insert("code".to_string(), Value::int(code));
        }
        // `X::InvalidType`'s message IS `Invalid typename '{typename}'` in
        // rakudo (same derive-don't-duplicate rule as `X::Syntax::Missing`
        // above). Without it, `throws-like …, X::InvalidType, typename => …`
        // matched the class and then died on "No such method 'typename'".
        if class_name == "X::InvalidType"
            && let Some(rest) = text.strip_prefix("Invalid typename '")
            && let Some(typename) = rest.strip_suffix('\'')
        {
            attrs.insert("typename".to_string(), Value::str_from(typename));
        }
        // `X::Syntax::Adverb`'s message IS `You can't adverb {what}` in
        // rakudo (same derive-don't-duplicate rule as the two above).
        if class_name == "X::Syntax::Adverb"
            && let Some(what) = text.strip_prefix("You can't adverb ")
        {
            let what = what.strip_suffix('.').unwrap_or(what);
            attrs.insert("what".to_string(), Value::str_from(what));
        }
        // `X::Syntax::Confused`'s message IS its `.reason` in rakudo (which
        // defaults to "Confused"); mutsu spells the same diagnosis as
        // "Confused. {reason}", so recover the reason from the text rather than
        // storing it twice (same derive-don't-duplicate rule as above).
        if class_name == "X::Syntax::Confused" {
            let reason = if text == "Confused" || text == "Confused." {
                Some("Confused")
            } else {
                // Only a real "Confused. {reason}" diagnosis carries a reason.
                // mutsu's *untyped* fallback renders the raw parser expectation
                // set ("parse error at line 1, column 8: expected ..."), which is
                // not a rakudo reason at all -- leaving `.reason` absent there
                // keeps a `reason => ...` matcher honestly unanswerable instead
                // of answering it with that blob.
                text.strip_prefix("Confused. ")
                    .filter(|r| !r.starts_with("parse error"))
            };
            if let Some(reason) = reason {
                attrs.insert("reason".to_string(), Value::str_from(reason));
                // rakudo's `message` is the reason itself: "Two terms in a
                // row", not mutsu's "Confused. Two terms in a row".
                attrs.insert("message".to_string(), Value::str_from(reason));
            }
        }
        // `X::Anon::Multi`'s message IS `An anonymous {routine-type} may not
        // take a {multiness} declarator` in rakudo, so both attributes the
        // roast tests match on (`multiness => 'multi'`,
        // `routine-type => 'method'`) come straight out of the text rather than
        // being spelled twice — the same derive-don't-duplicate rule as above.
        // The diagnosis is raised as a plain fatal parse error from several
        // parser sites, so deriving here covers all of them at once.
        if class_name == "X::Anon::Multi"
            && let Some(rest) = text.strip_prefix("An anonymous ")
            && let Some((routine_type, rest)) = rest.split_once(" may not take a ")
            && let Some(multiness) = rest.strip_suffix(" declarator")
        {
            attrs.insert("routine-type".to_string(), Value::str_from(routine_type));
            attrs.insert("multiness".to_string(), Value::str_from(multiness));
        }
        // `X::Syntax::InfixInTermPosition`'s message IS
        // `Preceding context expects a term, but found infix {infix} instead.`
        // in rakudo. The parser builds this diagnosis with a real `infix`
        // attribute, but it is raised SOFTLY (see `PError::infix_in_term_position`)
        // and only its `"X::Type: text"` message survives the alternative-driven
        // promotion, so re-derive the attribute here.
        if class_name == "X::Syntax::InfixInTermPosition"
            && let Some(rest) =
                text.strip_prefix("Preceding context expects a term, but found infix ")
            && let Some(infix) = rest.strip_suffix(" instead.")
        {
            attrs.insert("infix".to_string(), Value::str_from(infix));
        }
        // rakudo's whole X::Comp family carries `.pre`/`.post` (source text
        // around the eject point); `parse_program` computes these for every
        // typed parse diagnosis. Without them, a `throws-like …, X::…, pre =>
        // …` (or a handler that merely reads `.post` to build a message)
        // matched the class and then died on "No such method 'post'".
        if let Some(pre) = self.pre_context() {
            attrs
                .entry("pre".to_string())
                .or_insert_with(|| Value::str_from(pre));
        }
        if let Some(post) = self.post_context() {
            attrs
                .entry("post".to_string())
                .or_insert_with(|| Value::str_from(post));
        }
        if let Some(pos) = self.parse_pos() {
            attrs
                .entry("pos".to_string())
                .or_insert_with(|| Value::int(pos as i64));
        }
        if let Some(line) = self.line() {
            attrs.insert("line".to_string(), Value::int(line as i64));
        }
        if let Some(file) = self.source_file() {
            attrs
                .entry("filename".to_string())
                .or_insert_with(|| Value::str_from(file));
            attrs
                .entry("file".to_string())
                .or_insert_with(|| Value::str_from(file));
        }
        if let Some(bt) = backtrace() {
            attrs.insert("backtrace".to_string(), bt);
        }
        Value::make_instance(Symbol::intern(class_name), attrs)
    }

    /// Create a typed exception error with the given class name and attributes.
    /// This is the general-purpose constructor for structured exceptions.
    pub fn typed(class_name: &str, mut attrs: ValueMap) -> Self {
        let msg = attrs
            .get("message")
            .map(|v| v.to_string_value())
            .unwrap_or_else(|| class_name.to_string());
        if let Some(text) = attrs.get("message").map(Value::to_string_value) {
            let text = exception_message_text(class_name, &text);
            attrs.insert("message".to_string(), Value::str(text));
        }
        let ex = Value::make_instance(Symbol::intern(class_name), attrs);
        let mut err = Self::new(msg);
        err.exception = Some(Box::new(ex));
        err
    }

    /// `X::Localizer::NoContainer`: the prefix `localizer` (`temp` or `let`)
    /// stands over a value.
    // Cost: O(1).
    pub fn localizer_no_container(localizer: &str) -> Self {
        let mut attrs = ValueMap::default();
        attrs.insert("localizer".to_string(), Value::str_from(localizer));
        attrs.insert(
            "message".to_string(),
            Value::str(format!("Can only use '{localizer}' on a container")),
        );
        Self::typed("X::Localizer::NoContainer", attrs)
    }

    /// Create a typed exception with just a message attribute.
    /// Whether this is the "Method 'm' must be implemented by C because it
    /// is required by roles: R." composition error (`X::Comp::AdHoc`, as
    /// `resolve_class_stub_requirements` raises it for a role's stub method
    /// that the composed class does not implement).
    // Cost: O(m), m = message length.
    pub fn is_role_stub_unimplemented(&self) -> bool {
        self.message.starts_with("Method '")
            && self.message.contains("' must be implemented by ")
            && self.message.contains(" because it is required by roles: ")
    }

    pub fn typed_msg(class_name: &str, message: impl Into<String>) -> Self {
        let message = message.into();
        let mut attrs = HashMap::new();
        attrs.insert(
            "message".to_string(),
            Value::str(exception_message_text(class_name, &message)),
        );
        let ex = Value::make_instance(Symbol::intern(class_name), attrs);
        let mut err = Self::new(message);
        err.exception = Some(Box::new(ex));
        err
    }

    /// `X::Assignment::ToShaped` -- a flat list assigned to an array of the
    /// multi-dimensional `shape`.
    // Cost: O(d), d = dimensions.
    pub fn assignment_to_shaped(shape: &[usize]) -> Self {
        let shape = shape
            .iter()
            .map(|dim| dim.to_string())
            .collect::<Vec<_>>()
            .join(" ");
        Self::new(format!(
            "X::Assignment::ToShaped: Assignment to array with shape {shape} must provide structured data"
        ))
    }

    /// `X::Match::Bool` -- a `Bool` used as a matcher for `grep`/`first`
    /// (`(1,2).grep(True)`, `1,2,3.first($_ == 1)`). `routine` is the dotted
    /// method name Rakudo reports in `.type` (`.grep`, `.first`) regardless
    /// of whether the call site used the sub or method form. The human
    /// text comes from `format_exception_message()` so `.message`/`.Str`/
    /// `.gist` and this thrown error's own text all agree (storing it in a
    /// `message` attribute would shadow that table -- see
    /// `promise_vowed_error`).
    pub fn match_bool(routine: &str) -> Self {
        let mut attrs = HashMap::new();
        attrs.insert("type".to_string(), Value::str(routine.to_string()));
        let message = crate::value::exception_message::format_exception_message(
            "X::Match::Bool",
            &attrs.clone().into(),
        )
        .unwrap_or_default();
        let ex = Value::make_instance(crate::sym!("X::Match::Bool"), attrs);
        let mut err = Self::new(message);
        err.exception = Some(Box::new(ex));
        err
    }

    /// X::AdHoc - assignment through a readonly *binding* that still owns a
    /// container: a non-`is rw` sub/block parameter, or a `for`-loop named
    /// alias. Rakudo reports this as a plain `X::AdHoc`, not as the specific
    /// `X::Assignment::RO` it uses for immutable *values*.
    pub fn readonly_variable() -> Self {
        Self::new("Cannot assign to a readonly variable or a value")
    }

    /// X::AdHoc - assignment to a sigiled variable that has no container at
    /// all because it is bound straight to an immutable value (`my $x := 42`,
    /// `my constant $PI = 3.14`, a topic aliased to a literal).
    pub fn immutable_value() -> Self {
        Self::new("Cannot assign to an immutable value")
    }

    /// X::AdHoc - a raw-invocant lvalue method (`substr-rw`) called on a name
    /// with no writable container behind it: one bound straight to a value
    /// (`my $k := "lit"`, sigilless, `constant`) or a readonly parameter.
    pub fn requires_writeable_container(method: &str) -> Self {
        Self::new(format!("'{method}' requires a writeable container"))
    }

    /// X::AdHoc - a definiteness-constrained type object has no instances of
    /// its own; construction must target its unconstrained base type.
    // Cost: O(n), n = length of the name.
    pub fn constrained_type_instantiation(type_name: &str) -> Self {
        let shown = crate::value::user_facing_type_name(type_name);
        Self::new(format!(
            "You cannot create an instance of this type ({shown})"
        ))
    }

    /// X::AdHoc - an attribute is read or written on a type object, which has
    /// none. `type_name` may be the internal name of a lexical class.
    // Cost: O(n), n = length of the name.
    pub fn attributes_of_type_object(type_name: &str) -> Self {
        let shown = crate::value::user_facing_type_name(type_name);
        Self::new(format!(
            "Cannot look up attributes in a {shown} type object. Did you forget a '.new'?"
        ))
    }

    /// X::AdHoc - assignment to a sigiled variable bound straight to a TYPE
    /// OBJECT (`$s := IB; $s = 1`), rakudo's own wording for a `Scalar`
    /// assignment whose container holds a `:U` value rather than a concrete
    /// one. Distinct from [`Self::immutable_value`]: a literal bind (`$x :=
    /// 5`) dies with the generic "Cannot assign to an immutable value", while
    /// a type-object bind names the type.
    pub fn assign_requires_concrete_object(type_name: &str) -> Self {
        Self::new(format!(
            "{CONCRETE_OBJECT_REFUSAL} (got a {} type object instead)",
            type_name
        ))
    }

    /// Whether this is [`Self::assign_requires_concrete_object`]. Only a plain
    /// `$s = 1` is worded so: an element store (`$s<a> = 1`), `$s += 1` and
    /// `$s.push(1)` report the type object they cannot modify.
    // Cost: O(1).
    pub fn is_concrete_object_refusal(&self) -> bool {
        self.message.starts_with(CONCRETE_OBJECT_REFUSAL)
    }

    /// X::Assignment::RO - Cannot modify an immutable value
    pub fn assignment_ro(value: Option<&str>) -> Self {
        let msg = if let Some(v) = value {
            format!("Cannot modify an immutable value ({})", v)
        } else {
            "Cannot modify an immutable value".to_string()
        };
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(msg));
        if let Some(v) = value {
            attrs.insert("value".to_string(), Value::str(v.to_string()));
        }
        Self::typed("X::Assignment::RO", attrs)
    }

    /// The refusal of an assignment to a name that is bound to `value`:
    /// `$[1, 2]` is a read-only Scalar, any other value is no container.
    // Cost: O(g), g = the size of the value's gist.
    pub fn assignment_to_bound_value(value: Value) -> Self {
        let is_item = match value.view() {
            super::ValueView::Array(_, kind) => kind.is_itemized(),
            super::ValueView::Hash(_) => value.hash_is_itemized(),
            _ => false,
        };
        if is_item {
            Self::readonly_variable()
        } else {
            Self::assignment_ro_value(value)
        }
    }

    /// X::Assignment::RO for a store refused because the thing it would have
    /// written is immutable, rendered the way rakudo renders it: the refused
    /// value's TYPE and its `.gist` — "Cannot modify an immutable List
    /// ((1 2 3))", "... Range (1..3)", "... Int (1)". `Nil` takes rakudo's own
    /// dedicated wording, which names no value.
    ///
    /// The value itself is retained in the `value` attribute for exception
    /// matching (`X::Assignment::RO.value`), and its type name in `typename` —
    /// rakudo derives that attribute from the value, and a consumer that reads
    /// it (`Crane::Set`'s `X::Crane::OpSet::RO.new(:typename(.typename))`) must
    /// see the same thing whichever constructor raised the refusal.
    pub fn assignment_ro_value(value: Value) -> Self {
        let gist = crate::value::gist::gist_value(&value);
        Self::assignment_ro_value_with_gist(value, &gist)
    }

    /// [`Self::assignment_ro_value`] with the value's `.gist` text supplied by a
    /// caller that holds the interpreter: the pure `gist_value` has no
    /// `Class.new(public attrs)` form for a plain object, `.gist` does.
    pub fn assignment_ro_value_with_gist(value: Value, gist: &str) -> Self {
        // A user class's instance names its own class; the static builtin name
        // of an object is `Any`.
        // A value held in a binding cell names the type of what the cell holds
        // (`Int+{<anon|1>}`), not the cell's.
        let held = value.clone().into_deref();
        let typename = if matches!(
            held.view(),
            super::ValueView::Instance { .. } | super::ValueView::Mixin(..)
        ) {
            crate::value::types::what_type_name(&held)
        } else {
            crate::value::type_name::value_type_name(&held).to_string()
        };
        let message = if matches!(value.view(), super::ValueView::Nil) {
            "Cannot modify an immutable Nil value".to_string()
        } else if let super::ValueView::Package(class) = held.view() {
            format!(
                "Cannot modify an immutable '{}' type object",
                crate::value::user_facing_type_name(class.as_str())
            )
        } else {
            format!(
                "Cannot modify an immutable {} ({})",
                typename,
                crate::value::exception_message::shorten_assignment_ro_gist(gist)
            )
        };
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message));
        attrs.insert("typename".to_string(), Value::str(typename));
        attrs.insert("value".to_string(), value);
        Self::typed("X::Assignment::RO", attrs)
    }

    /// X::Role::Initialization - supplied an initialization value to a role that
    /// does not have exactly one public attribute.
    pub fn role_initialization(role_name: &str) -> Self {
        let msg = format!(
            "Can only supply an initialization value for a role if it has a single public attribute, but this is not the case for '{}'",
            role_name
        );
        let mut attrs = ValueMap::default();
        attrs.insert("role".to_string(), Value::str(role_name.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Role::Initialization", attrs)
    }

    /// X::Role::Instantiation - a role body statement died while the role was
    /// being instantiated for a concrete parameterisation (`R[Int]`), so the
    /// parameterisation is rejected. Wraps the original error, whose message is
    /// re-indented under an "exception details:" header as Rakudo renders it.
    pub fn role_instantiation(role_name: &str, inner: Self) -> Self {
        let inner_type = inner
            .exception
            .as_deref()
            .and_then(|ex| match ex.view() {
                super::ValueView::Instance { class_name, .. } => Some(class_name.resolve()),
                _ => None,
            })
            .unwrap_or_else(|| "X::AdHoc".to_string());
        let details = inner
            .message
            .lines()
            .map(|line| format!("    {line}"))
            .collect::<Vec<_>>()
            .join("\n");
        let msg = format!(
            "Could not instantiate role '{role_name}' because it died with {inner_type}; exception details:\n\n{details}\n"
        );
        let mut attrs = ValueMap::default();
        attrs.insert(
            "role".to_string(),
            Value::package(Symbol::intern(role_name)),
        );
        if let Some(ex) = inner.exception {
            attrs.insert("exception".to_string(), *ex);
        }
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Role::Instantiation", attrs)
    }

    /// X::Assignment::RO with typename - Cannot modify an immutable value of a given type
    // Cost: O(n), n = length of the texts.
    pub fn assignment_ro_typename(typename: &str, repr: &str) -> Self {
        let typename = &*crate::value::user_facing_type_name(typename);
        let msg = format!("Cannot modify an immutable {} ({})", typename, repr);
        let mut attrs = ValueMap::default();
        attrs.insert("typename".to_string(), Value::str(typename.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Assignment::RO", attrs)
    }

    /// X::Assignment::RO - assigning to a type object (`Int = 5`, `class Foo
    /// {}; Foo = 5`). Rakudo's own wording names the type, not a value repr
    /// ("Cannot modify an immutable 'Int' type object", no `(...)`), so this
    /// does not reuse `assignment_ro_typename`'s "TYPE (VALUE)" shape.
    // Cost: O(n), n = length of the name.
    pub fn assignment_ro_type_object(name: &str) -> Self {
        // A lexical class is known here by its internal name.
        let name = &*crate::value::user_facing_type_name(name);
        let msg = format!("Cannot modify an immutable '{}' type object", name);
        let mut attrs = ValueMap::default();
        attrs.insert("typename".to_string(), Value::str(name.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Assignment::RO", attrs)
    }

    /// X::Assignment::RO - assigning to the bare `Nil` term (`Nil = 5`).
    /// Rakudo's wording is its own special case ("Cannot modify an immutable
    /// Nil value"), distinct from both the typed-value and type-object forms.
    pub fn assignment_ro_nil() -> Self {
        let msg = "Cannot modify an immutable Nil value".to_string();
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Assignment::RO", attrs)
    }

    /// X::Str::Numeric - Cannot convert string to number
    pub fn str_numeric(source: &str, reason: &str) -> Self {
        let msg = format!("Cannot convert string '{}' to number: {}", source, reason);
        let mut attrs = ValueMap::default();
        attrs.insert("source".to_string(), Value::str(source.to_string()));
        attrs.insert("reason".to_string(), Value::str(reason.to_string()));
        attrs.insert("target-name".to_string(), Value::str("Numeric".to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Str::Numeric", attrs)
    }

    /// X::OutOfRange - Index out of range
    pub fn out_of_range(what: &str, got: Value, range: &str) -> Self {
        let msg = format!(
            "Index out of range. Is: {}, should be in {}",
            got.to_string_value(),
            range
        );
        let mut attrs = ValueMap::default();
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        attrs.insert("got".to_string(), got);
        attrs.insert("range".to_string(), Value::str(range.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::OutOfRange", attrs)
    }

    /// X::OutOfRange naming the value that is out of range (`what`):
    /// `"<what> out of range. Is: <got>, should be in <range>"`.
    // Cost: O(1) plus `got`'s Str.
    pub fn out_of_range_named(what: &str, got: Value, range: &str) -> Self {
        let msg = format!(
            "{what} out of range. Is: {}, should be in {range}",
            got.to_string_value()
        );
        let mut attrs = ValueMap::default();
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        attrs.insert("got".to_string(), got);
        attrs.insert("range".to_string(), Value::str(range.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::OutOfRange", attrs)
    }

    /// Create a Failure wrapping an X::OutOfRange exception.
    /// Used when operations should soft-fail (return Failure) rather than throw.
    pub fn out_of_range_failure(what: &str, got: Value, range: &str) -> Value {
        // The positional callers (`Index`, `start`) read "Index out of range";
        // any other `what` names itself, as `X::OutOfRange.message` does.
        let head = match what {
            "Index" | "start" => "Index",
            other => other,
        };
        let msg = format!(
            "{head} out of range. Is: {}, should be in {}",
            got.to_string_value(),
            range
        );
        let mut attrs = HashMap::new();
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        attrs.insert("got".to_string(), got);
        attrs.insert("range".to_string(), Value::str(range.to_string()));
        attrs.insert("comment".to_string(), Value::package(crate::sym!("Any")));
        attrs.insert("message".to_string(), Value::str(msg));
        let ex = Value::make_instance(crate::sym!("X::OutOfRange"), attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), ex);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// Create a Failure wrapping the `X::AdHoc` raku's `Any.AT-KEY` fails with:
    /// a value that does not do `Associative` cannot be subscripted by key.
    /// `Any:U` is the exception — a type object answers `Any` instead — so the
    /// caller decides whether to build this at all.
    pub fn assoc_indexing_failure(type_name: &str) -> Value {
        Self::adhoc_failure(&format!(
            "Type {} does not support associative indexing.",
            type_name
        ))
    }

    /// Create a Failure wrapping an `X::NYI` for `feature` ("Cat object"):
    /// rakudo's `"a" x Inf` is not an exception but this Failure, since
    /// repeating without bound would need a lazy `Cat`.
    pub fn nyi_failure(feature: &str) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert("feature".to_string(), Value::str(feature.to_string()));
        attrs.insert(
            "message".to_string(),
            Value::str(format!("{feature} not yet implemented. Sorry.")),
        );
        let ex = Value::make_instance(crate::sym!("X::NYI"), attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), ex);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// Create a Failure wrapping an `X::StubCode`: what rakudo's stubbed
    /// `Exception.message` (`method message() { ... }`) fails with when a class
    /// that is an `Exception` never implemented `message`.
    pub fn stub_code_failure() -> Value {
        let mut attrs = HashMap::new();
        attrs.insert(
            "message".to_string(),
            Value::str("Stub code executed".to_string()),
        );
        let ex = Value::make_instance(crate::sym!("X::StubCode"), attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), ex);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// Create a Failure wrapping an `X::AdHoc` carrying `message`.
    pub fn adhoc_failure(message: &str) -> Value {
        let mut attrs = HashMap::new();
        attrs.insert("message".to_string(), Value::str(message.to_string()));
        let ex = Value::make_instance(crate::sym!("X::AdHoc"), attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), ex);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// Create a Failure wrapping an `X::TypeCheck` for `operation` (`"converting
    /// element #0 to .chr"`): `got` is not an `expected`.
    pub fn type_check_operation_failure(operation: &str, got: Value, expected: &str) -> Value {
        let message = format!(
            "Type check failed in {operation}; expected {expected} but got {} ({})",
            crate::value::types::what_type_name(&got),
            crate::value::raku_repr::raku_value(&got)
        );
        let mut attrs = HashMap::new();
        attrs.insert("operation".to_string(), Value::str(operation.to_string()));
        attrs.insert(
            "expected".to_string(),
            Value::package(Symbol::intern(expected)),
        );
        attrs.insert("got".to_string(), got);
        attrs.insert("message".to_string(), Value::str(message));
        let ex = Value::make_instance(crate::sym!("X::TypeCheck"), attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), ex);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// Create a Failure wrapping an X::Numeric::Underflow exception.
    pub fn numeric_underflow_failure() -> Value {
        let mut attrs = HashMap::new();
        attrs.insert(
            "message".to_string(),
            Value::str("Numeric underflow".to_string()),
        );
        let ex = Value::make_instance(crate::sym!("X::Numeric::Underflow"), attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), ex);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// Create a Failure wrapping an X::Numeric::Overflow exception.
    pub fn numeric_overflow_failure() -> Value {
        let mut attrs = HashMap::new();
        attrs.insert(
            "message".to_string(),
            Value::str("Numeric overflow".to_string()),
        );
        let ex = Value::make_instance(crate::sym!("X::Numeric::Overflow"), attrs);
        let mut failure_attrs = HashMap::new();
        failure_attrs.insert("exception".to_string(), ex);
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// A `.map`/`.grep` callback of `arity` parameters for which only `got`
    /// elements are left.
    // Cost: O(1).
    pub fn too_few_elements(arity: usize, got: usize) -> Self {
        Self::new(format!(
            "Too few positionals passed; expected {arity} arguments but got {got}"
        ))
    }
}

/// The `message` an exception of `class_name` carries for the error text
/// `text`. `X::Undeclared::Symbols` builds its message as one line per
/// report, each ending in a newline, so it ends with one (#20013):
/// `try EVAL q[foo()]; $!.message` is `"Undeclared routine:\n    foo used at
/// line 1\n"`. The error's own text (what the uncaught report prints) is
/// left as it is.
// Cost: O(n), n = length of `text`.
pub use crate::ast::compile_error_typed::exception_message_text;
