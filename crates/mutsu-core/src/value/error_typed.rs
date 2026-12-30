//! `RuntimeError` constructors for declaration/syntax/typecheck errors,
use super::ValueView;
use super::expected_type_object;
use super::{RuntimeError, Value};
use crate::ast::compile_error::CompileError;
use crate::value::ValueMap;
use std::collections::HashMap;

/// What rakudo adds when the implicit default of an omitted optional parameter
/// fails the parameter's constraint.
pub(super) const OMITTED_OPTIONAL_NOTE: &str = "The parameter is optional and was not passed an argument, so its\n\
    implicit default value was checked against the constraint. Give the\n\
    parameter a default value that satisfies the constraint, mark it as\n\
    required, or make the constraint accept the implicit default.";

/// The text of `X::Parameter::InvalidConcreteness`: a `:D` parameter (or
/// invocant) was given a type object, or a `:U` one an object. Rakudo wraps it
/// at 72 columns, so where the line breaks depends on the names.
// Cost: O(n), n = length of the message.
pub(super) fn invalid_concreteness_message(
    expected: &str,
    got: &str,
    routine: &str,
    param: &str,
    should_be_concrete: bool,
    param_is_invocant: bool,
) -> String {
    let (kind, actual_kind, hint) = if should_be_concrete {
        ("an object instance", "a type object", ".new")
    } else {
        ("a type object", "an object instance", "multi")
    };
    let who = if param_is_invocant {
        format!("Invocant of method '{routine}'")
    } else {
        format!("Parameter '{param}' of routine '{routine}'")
    };
    let text = format!(
        "{who} must be {kind} of type '{expected}', not {actual_kind} of type '{got}'. Did you \
         forget a '{hint}'?"
    );
    crate::word_wrap::naive_word_wrap(&text, 72)
}

impl RuntimeError {
    /// `X::PoisonedAlias` for the bare key `name` of several enums of a scope,
    /// the last of which is `enum_name`.
    // Cost: O(n), n = length of the names.
    pub fn poisoned_enum_alias(name: &str, enum_name: &str) -> Self {
        // A `my` enum's name carries its declaration site: name it as written.
        let enum_name = crate::value::type_arg_display_name(enum_name).into_owned();
        let message = format!(
            "Cannot directly use poisoned alias '{name}' because it was declared by \
             several enums. Please access it via explicit package name like: \
             '{enum_name}::{name}'"
        );
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message));
        attrs.insert("alias".to_string(), Value::str(name.to_string()));
        attrs.insert("package-name".to_string(), Value::str(enum_name));
        attrs.insert("package-type".to_string(), Value::str("enum".to_string()));
        Self::typed("X::PoisonedAlias", attrs)
    }

    /// X::Syntax::Number::RadixOutOfRange - a radix outside 2..36, either in a
    /// `:45<abcd>` literal (compile time) or in `.parse-base(45)` (run time).
    /// rakudo's message IS `Radix {radix} out of range (allowed: 2..36)` for
    /// both, and `roast/S32-exceptions/misc2.t` matches `radix => 45`.
    /// Verified against `raku -e ':45<abcd>'` and `raku -e '"z".parse-base(45)'`.
    pub fn radix_out_of_range(radix: i64) -> Self {
        Self::from_compile_error(CompileError::radix_out_of_range(radix))
    }

    /// X::Method::InvalidQualifier - `1.List::join`: a qualified method call
    /// whose qualifier is neither inherited nor done by the invocant.
    ///
    /// rakudo carries the real `invocant` VALUE (not its type name) and the
    /// `qualifier-type` TYPE OBJECT (not its name) alongside the method name,
    /// and `roast/S32-exceptions/misc2.t` matches on all three
    /// (`invocant => 1`, `qualifier-type => List`) — so neither can be
    /// re-derived from the message text, which only holds the two type names.
    /// The message itself is rakudo's verbatim wording, verified against
    /// `raku -e '1.List::join'`.
    pub fn invalid_qualifier(
        method: &str,
        qualifier: &str,
        invocant: Value,
        invocant_type: &str,
    ) -> Self {
        let msg = format!(
            "Cannot dispatch to method {} on {} because it is not inherited or done by {}",
            method,
            crate::value::user_facing_type_name(qualifier),
            crate::value::user_facing_type_name(invocant_type)
        );
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(msg.clone()));
        attrs.insert("method".to_string(), Value::str(method.to_string()));
        attrs.insert("invocant".to_string(), invocant);
        attrs.insert(
            "qualifier-type".to_string(),
            Value::package(crate::symbol::Symbol::intern(qualifier)),
        );
        let ex = Value::make_instance(crate::sym!("X::Method::InvalidQualifier"), attrs);
        // Keep the `"X::Type: text"` message spelling the previous plain
        // `RuntimeError` here used, so anything matching on the rendered text
        // (and the type-name recovery in `exception_value`) is unaffected.
        let mut err = Self::new(format!("X::Method::InvalidQualifier: {msg}"));
        err.exception = Some(Box::new(ex));
        err
    }

    /// Whether this is the [`Self::invalid_qualifier`] of the qualified call
    /// `name` (`List::join`): its last part is the method, the rest the
    /// qualifier the invocant does not have.
    // Cost: O(|name|).
    pub fn is_invalid_qualifier_for(&self, name: &str) -> bool {
        let Some((qualifier, method)) = name.rsplit_once("::") else {
            return false;
        };
        let Some(ValueView::Instance {
            class_name,
            attributes,
            ..
        }) = self.exception.as_deref().map(Value::view)
        else {
            return false;
        };
        if class_name != crate::sym!("X::Method::InvalidQualifier") {
            return false;
        }
        let attributes = attributes.as_map();
        let is =
            |key: crate::symbol::Symbol, wanted: &str| match attributes.get(key).map(Value::view) {
                Some(ValueView::Package(ty)) => {
                    ty.as_str() == wanted
                        || crate::value::user_facing_type_name(ty.as_str()) == wanted
                }
                Some(ValueView::Str(text)) => text.as_str() == wanted,
                _ => false,
            };
        is(crate::sym!("method"), method) && is(crate::sym!("qualifier-type"), qualifier)
    }

    /// X::Undeclared - Undeclared name
    pub fn undeclared(what: &str, name: &str) -> Self {
        let msg = format!("Undeclared {} '{}'", what, name);
        let mut attrs = ValueMap::default();
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        attrs.insert("symbol".to_string(), Value::str(name.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Undeclared", attrs)
    }

    /// X::Undeclared for a *variable* read that found no declaration.
    ///
    /// Rakudo splits the two undeclared families by what the symbol is, not by
    /// when it was noticed: a variable is `X::Undeclared` (`Variable '$x' is
    /// not declared`) and a bareword/routine is `X::Undeclared::Symbols`
    /// (`Undeclared routine:\n    zzz used at line 1`). `$x ~~ X::Undeclared`
    /// is False for the Symbols variant — the two classes share the `X::Comp`
    /// role, not a superclass — so answering with the wrong one is visible to
    /// `throws-like`.
    ///
    /// `name` is an env key, which for scalars carries no sigil; the reported
    /// symbol always does.
    pub fn undeclared_variable(name: &str) -> Self {
        let symbol = match name.as_bytes().first() {
            Some(b'$' | b'@' | b'%' | b'&') => name.to_string(),
            _ => format!("${name}"),
        };
        let mut attrs = ValueMap::default();
        attrs.insert("what".to_string(), Value::str("Variable".to_string()));
        attrs.insert("symbol".to_string(), Value::str(symbol.clone()));
        attrs.insert("name".to_string(), Value::str(symbol.clone()));
        attrs.insert("post".to_string(), Value::str(symbol.clone()));
        attrs.insert("highexpect".to_string(), Value::array(vec![]));
        attrs.insert("suggestions".to_string(), Value::array(vec![]));
        attrs.insert(
            "message".to_string(),
            Value::str(format!("Variable '{symbol}' is not declared")),
        );
        Self::typed("X::Undeclared", attrs)
    }

    /// X::Undeclared::Symbols - Undeclared name (symbols variant)
    pub fn undeclared_symbols(message: impl Into<String>) -> Self {
        Self::typed_msg("X::Undeclared::Symbols", message)
    }

    /// X::Undeclared::Symbols for a routine, carrying a `routine_suggestion`
    /// hash `{ name => [close names] }` (empty list when there is no match).
    pub fn undeclared_routine_symbols(
        name: &str,
        message: impl Into<String>,
        suggestions: Vec<String>,
    ) -> Self {
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message.into()));
        attrs.insert("symbol".to_string(), Value::str(name.to_string()));
        let arr: Vec<Value> = suggestions.iter().cloned().map(Value::str).collect();
        let mut map = ValueMap::default();
        map.insert(name.to_string(), Value::array(arr.clone()));
        attrs.insert("routine_suggestion".to_string(), Value::hash(map));
        // Also expose a flat `suggestions` list so `.suggestions` is uniformly
        // available on X::Undeclared::Symbols (some call sites check it directly).
        attrs.insert("suggestions".to_string(), Value::array(arr));
        Self::typed("X::Undeclared::Symbols", attrs)
    }

    /// X::Undeclared::Symbols for a type/bareword, carrying a `type_suggestion`
    /// hash `{ name => [close names] }` plus a flat `suggestions` list.
    pub fn undeclared_type_symbols(
        name: &str,
        message: impl Into<String>,
        suggestions: Vec<String>,
    ) -> Self {
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(message.into()));
        attrs.insert("symbol".to_string(), Value::str(name.to_string()));
        let arr: Vec<Value> = suggestions.iter().cloned().map(Value::str).collect();
        let mut map = ValueMap::default();
        map.insert(name.to_string(), Value::array(arr.clone()));
        attrs.insert("type_suggestion".to_string(), Value::hash(map));
        attrs.insert("suggestions".to_string(), Value::array(arr));
        Self::typed("X::Undeclared::Symbols", attrs)
    }

    /// X::CompUnit::UnsatisfiedDependency listing the repositories searched,
    /// head first, one per line, as rakudo's message does.
    // Cost: O(r), r = the repositories listed.
    pub fn unsatisfied_dependency_in(module: &str, repos: &[String]) -> Self {
        let mut msg = format!("Could not find {module} in:");
        for repo in repos {
            msg.push_str("\n    ");
            msg.push_str(repo);
        }
        let mut attrs = ValueMap::default();
        attrs.insert("specification".to_string(), Value::str(module.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::CompUnit::UnsatisfiedDependency", attrs)
    }

    /// X::Redeclaration - Redeclared symbol
    pub fn redeclaration(what: &str, name: &str) -> Self {
        let msg = format!("Redeclaration of {} '{}'", what, name);
        let mut attrs = ValueMap::default();
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        attrs.insert("symbol".to_string(), Value::str(name.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Redeclaration", attrs)
    }

    /// X::Redeclaration for routine - includes "multi" suggestion in message
    pub fn redeclaration_routine(name: &str) -> Self {
        let msg = format!(
            "Redeclaration of routine '{}'. Did you mean to declare a multi-sub?",
            name
        );
        let mut attrs = ValueMap::default();
        attrs.insert("what".to_string(), Value::str("routine".to_string()));
        attrs.insert("symbol".to_string(), Value::str(name.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Redeclaration", attrs)
    }

    /// `X::Method::NotFound` for a meta-object-protocol method genuinely
    /// absent from a given metaclass (e.g. `.^auth`/`.^ver`/`.^trusts` on a
    /// bare `package`, which composes `PackageHOW` rather than `ClassHOW`).
    /// Unlike `runtime::did_you_mean::method_not_found`, this never appends a "Did you
    /// mean...?" suggestion: the candidate pool there is ordinary object
    /// methods, which have nothing to do with a missing MOP introspection
    /// method and produce nonsense matches (`auth` ~ `put`).
    pub fn meta_method_not_found(method: &str, typename: &str) -> Self {
        let msg = format!(
            "No such method '{}' for invocant of type '{}'",
            method, typename
        );
        let mut attrs = ValueMap::default();
        attrs.insert("method".to_string(), Value::str(method.to_string()));
        attrs.insert("typename".to_string(), Value::str(typename.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Method::NotFound", attrs)
    }

    /// X::Obsolete - Obsolete syntax
    pub fn obsolete(old: &str, replacement: &str) -> Self {
        Self::from_compile_error(CompileError::obsolete(old, replacement))
    }

    /// X::Syntax::Variable::MissingInitializer - a declaration with no value
    /// whose subset type needs one (the parser refuses a written `:D`).
    ///
    /// `.type` is the declared type as written and `.what` names the kind of
    /// declaration.
    pub fn missing_initializer(type_display: &str) -> Self {
        let msg =
            format!("Variable definition of type {type_display} needs to be given an initializer");
        let mut attrs = ValueMap::default();
        attrs.insert("type".to_string(), Value::str(type_display.to_string()));
        attrs.insert("what".to_string(), Value::str("variable".to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Syntax::Variable::MissingInitializer", attrs)
    }

    /// X::Numeric::CannotConvert of a number that has no `target`: `NaN` as an `Int`.
    // Cost: O(1).
    pub fn cannot_convert_number(number: f64, target: &str) -> Self {
        let source = Value::num(number);
        let msg = format!("Cannot convert {} to {target}", source.to_string_value());
        let mut attrs = ValueMap::default();
        attrs.insert("source".to_string(), source);
        attrs.insert("target".to_string(), Value::str(target.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Numeric::CannotConvert", attrs)
    }

    /// X::Immutable - Cannot modify an immutable value
    pub fn immutable(typename: &str, method: &str) -> Self {
        let msg = format!("Cannot call '{}' on an immutable '{}'", method, typename);
        let mut attrs = ValueMap::default();
        attrs.insert("typename".to_string(), Value::str(typename.to_string()));
        attrs.insert("method".to_string(), Value::str(method.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Immutable", attrs)
    }

    /// X::Supply::New - Supply cannot be constructed directly
    pub fn supply_new() -> Self {
        let msg = "Cannot directly create a Supply. You might want:\n \
                   - To use a Supplier in order to get a live supply\n \
                   - To use Supply.on-demand to create an on-demand supply\n \
                   - To create a Supply using a supply block";
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(msg.to_string()));
        Self::typed("X::Supply::New", attrs)
    }

    /// X::Cannot::Lazy - Cannot .elems a lazy list
    pub fn cannot_lazy(action: &str) -> Self {
        let msg = format!("Cannot .{} a lazy list", action);
        let mut attrs = ValueMap::default();
        attrs.insert("action".to_string(), Value::str(action.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Cannot::Lazy", attrs)
    }

    /// X::Cannot::Lazy whose `action` is the method spelled as rakudo does
    /// (`.elems`), as `Seq.elems` raises on a lazy sequence.
    pub fn cannot_lazy_action(action: &str) -> Self {
        let msg = format!("Cannot {action} a lazy list");
        let mut attrs = ValueMap::default();
        attrs.insert("action".to_string(), Value::str(action.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Cannot::Lazy", attrs)
    }

    /// A Failure wrapping [`Self::cannot_lazy_action`]: `Seq.elems` on a lazy
    /// sequence soft-fails rather than throwing.
    pub fn cannot_lazy_action_failure(action: &str) -> Value {
        let err = Self::cannot_lazy_action(action);
        let mut failure_attrs = HashMap::new();
        if let Some(ex) = err.exception {
            failure_attrs.insert("exception".to_string(), *ex);
        }
        crate::value::failure_class::new_failure(failure_attrs)
    }

    /// X::Cannot::Lazy with an action string and "onto" type (e.g., for .Capture on lazy lists)
    pub fn cannot_lazy_with_action(action: &str, onto: &str) -> Self {
        let msg = format!("Cannot {} a lazy list onto a {}", action, onto);
        let mut attrs = ValueMap::default();
        attrs.insert("action".to_string(), Value::str(action.to_string()));
        attrs.insert("what".to_string(), Value::str(onto.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Cannot::Lazy", attrs)
    }

    /// X::Cannot::Lazy with a `what` attribute (e.g., for coercion to Bag/Set/Mix)
    pub fn cannot_lazy_what(what: &str) -> Self {
        let msg = format!("Cannot coerce a lazy list onto a {}", what);
        let mut attrs = ValueMap::default();
        attrs.insert("action".to_string(), Value::str("coerce".to_string()));
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Cannot::Lazy", attrs)
    }

    /// X::Syntax::Confused with a reason attribute (for "Two terms in a row" etc.)
    pub fn syntax_confused_with_reason(reason: impl Into<String>) -> Self {
        let reason = reason.into();
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(reason.clone()));
        attrs.insert("reason".to_string(), Value::str(reason));
        Self::typed("X::Syntax::Confused", attrs)
    }

    /// X::ControlFlow::Return - Return outside of routine.
    ///
    /// rakudo uses two different wordings depending on whether a routine ever
    /// dynamically enclosed the `return` at all. Verified against `raku`
    /// (ADR-0037 §1.1(c)): a `return` with *no* lexically-enclosing routine
    /// (`out_of_dynamic_scope == false`) reports "Attempt to return outside of
    /// any Routine"; a `return` whose lexical target routine WAS on the
    /// dynamic call stack at some point but is not anymore
    /// (`out_of_dynamic_scope == true` — a signal that escaped every frame, or
    /// an `EVAL ..., context => $ctx` whose `$ctx` names a routine that has
    /// already returned) reports the fuller "Attempt to return outside of
    /// immediately-enclosing Routine (i.e. `return` execution is outside the
    /// dynamic scope of the Routine where `return` was used)".
    pub fn controlflow_return(out_of_dynamic_scope: bool) -> Self {
        let msg = if out_of_dynamic_scope {
            "Attempt to return outside of immediately-enclosing Routine (i.e. \
             `return` execution is outside the dynamic scope of the Routine \
             where `return` was used)"
                .to_string()
        } else {
            "Attempt to return outside of any Routine".to_string()
        };
        let mut attrs = ValueMap::default();
        attrs.insert("message".to_string(), Value::str(msg));
        attrs.insert(
            "out-of-dynamic-scope".to_string(),
            Value::Bool(out_of_dynamic_scope),
        );
        Self::typed("X::ControlFlow::Return", attrs)
    }

    /// X::TypeCheck::Assignment - Type check failed in assignment (with optional symbol).
    /// raku exposes `.expected` as the expected type OBJECT and `.got` as the
    /// offending VALUE; the message still names the value's type.
    ///
    /// `repr` is the `(repr)` tail of the message (`""` for none). An object's
    /// repr is its `.raku`, a method call, so the caller supplies it:
    /// `Interpreter::typecheck_assignment_failure` renders it, and
    /// `runtime::utils::value_short_repr` answers for every other value.
    pub fn typecheck_assignment_with_repr(
        expected: &str,
        got_value: &Value,
        symbol: Option<&str>,
        repr: &str,
    ) -> Self {
        let got_type = match got_value.view() {
            // `what_type_name` answers `Array` for a List too.
            ValueView::Array(_, kind) if !kind.is_real_array() => "List".to_string(),
            _ => crate::value::types::what_type_name(got_value),
        };
        // A package-scoped enum, a lexical type and an anonymous `where`
        // subset (`<anon>`) are named the way rakudo spells them (#9654,
        // ADR-0047), through the one display helper.
        let shown_expected = crate::value::type_arg_display_name(expected);
        // Rakudo's wording is `expected X but got Y (repr)` — the `(repr)` tail
        // is present for any value with a short representation. Kept identical
        // to `runtime::utils::type_check_assignment_error`, which builds the
        // same message on the other assignment paths.
        let got = if repr.is_empty() {
            got_type
        } else {
            format!("{} {}", got_type, repr)
        };
        let mut msg = if let Some(sym) = symbol {
            format!(
                "Type check failed in assignment to {}; expected {} but got {}",
                sym, shown_expected, got
            )
        } else {
            format!(
                "Type check failed in assignment; expected {} but got {}",
                shown_expected, got
            )
        };
        if is_nominal_type_object_of(expected, got_value) {
            msg.push_str(" (perhaps Nil was assigned to a :D which had no default?)");
        }
        let mut attrs = ValueMap::default();
        attrs.insert("expected".to_string(), expected_type_object(expected));
        attrs.insert("got".to_string(), got_value.clone());
        if let Some(sym) = symbol {
            attrs.insert("symbol".to_string(), Value::str(sym.to_string()));
        }
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::TypeCheck::Assignment", attrs)
    }

    /// X::Parameter::InvalidConcreteness - Invocant concreteness mismatch.
    /// `param` is the parameter as an error names it, or a scalar's bare name;
    /// `self` is an invocant without a name.
    pub fn parameter_invalid_concreteness(
        expected: &str,
        got: &str,
        routine: &str,
        param: &str,
        should_be_concrete: bool,
        param_is_invocant: bool,
    ) -> Self {
        // A lexical class is known here by its internal name.
        let expected = &*crate::value::user_facing_type_name(expected);
        let got = &*crate::value::user_facing_type_name(got);
        let is_anonymous = crate::value::signature::is_anonymous_param_name(param)
            || param == "<anon>"
            || (param_is_invocant && param == "self");
        let display_param = if is_anonymous {
            "<anon>".to_string()
        } else if let Some(sigilless) = param.strip_prefix('\\') {
            sigilless.to_string()
        } else if param.starts_with(['$', '@', '%', '&']) {
            param.to_string()
        } else {
            format!("${}", param)
        };
        let msg = invalid_concreteness_message(
            expected,
            got,
            routine,
            &display_param,
            should_be_concrete,
            param_is_invocant,
        );
        let mut attrs = ValueMap::default();
        attrs.insert("expected".to_string(), Value::str(expected.to_string()));
        attrs.insert("got".to_string(), Value::str(got.to_string()));
        // An anonymous routine has no name; only the message says `<anon>`.
        let routine_name = if routine == "<anon>" { "" } else { routine };
        attrs.insert("routine".to_string(), Value::str(routine_name.to_string()));
        attrs.insert("param".to_string(), Value::str(display_param));
        attrs.insert(
            "should-be-concrete".to_string(),
            Value::Bool(should_be_concrete),
        );
        attrs.insert(
            "param-is-invocant".to_string(),
            Value::Bool(param_is_invocant),
        );
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Parameter::InvalidConcreteness", attrs)
    }

    /// X::IO::Closed - IO::Handle is closed
    pub fn io_closed(trying: &str) -> Self {
        let msg = format!("Cannot do '{}' on a closed handle", trying);
        let mut attrs = ValueMap::default();
        attrs.insert("trying".to_string(), Value::str(trying.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::IO::Closed", attrs)
    }

    /// X::IO::BinaryMode - a text method on a handle with no encoding
    // Cost: O(n), n = chars of the method's name.
    pub fn io_binary_mode(trying: &str) -> Self {
        let msg = format!("Cannot do '{trying}' on a handle in binary mode");
        let mut attrs = ValueMap::default();
        attrs.insert("trying".to_string(), Value::str(trying.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::IO::BinaryMode", attrs)
    }

    /// X::Bind with no target: a `:=` whose left-hand side cannot be bound
    /// at all (a slice in a chained subscript, #18535).
    // Cost: O(1).
    pub fn bind_lhs() -> Self {
        let mut attrs = ValueMap::default();
        attrs.insert(
            "message".to_string(),
            Value::str_from("Cannot use bind operator with this left-hand side"),
        );
        Self::typed("X::Bind", attrs)
    }

    /// X::Bind - Cannot bind to a thing
    pub fn bind(target: &str) -> Self {
        let target = super::display::user_facing_type_name(target);
        let msg = format!("Cannot bind to {}", target);
        let mut attrs = ValueMap::default();
        attrs.insert("target".to_string(), Value::str(target.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Bind", attrs)
    }

    /// The error rakudo raises when an `Int` too wide for 64 bits is unboxed
    /// into a native integer (`my int $x = 2**100`, an `int` parameter, a
    /// native array element, a NativeCall argument). One message for every
    /// site that unboxes: a per-site copy had already dropped the hint.
    // Cost: O(1).
    pub fn cannot_unbox_bigint(bits: u64) -> Self {
        Self::new(format!(
            "Cannot unbox {bits} bit wide bigint into native integer. Did you mix int and Int or literals?"
        ))
    }

    /// A negative big integer stored into an unsigned native.
    pub fn cannot_unbox_negative_bigint() -> Self {
        Self::new("Cannot unbox negative bigint into native unsigned integer".to_string())
    }

    /// X::Assignment::ArrayShapeMismatch - a shaped array assigned to an array
    /// of another shape.
    pub fn array_shape_mismatch(source: &[usize], target: &[usize]) -> Self {
        let text = |shape: &[usize]| {
            shape
                .iter()
                .map(usize::to_string)
                .collect::<Vec<_>>()
                .join(" ")
        };
        let list =
            |shape: &[usize]| Value::array(shape.iter().map(|&d| Value::int(d as i64)).collect());
        let mut attrs = ValueMap::default();
        attrs.insert("action".to_string(), Value::str("assign".to_string()));
        attrs.insert("source-shape".to_string(), list(source));
        attrs.insert("target-shape".to_string(), list(target));
        attrs.insert(
            "message".to_string(),
            Value::str(format!(
                "Cannot assign an array of shape {} to an array of shape {}",
                text(source),
                text(target)
            )),
        );
        Self::typed("X::Assignment::ArrayShapeMismatch", attrs)
    }

    /// X::IllegalDimensionInShape - Illegal dimension in shaped array declaration
    pub fn illegal_dimension_in_shape(dim: i64) -> Self {
        let msg = format!(
            "Illegal dimension in shape: {}. All dimensions must be integers bigger than 0",
            dim
        );
        let mut attrs = ValueMap::default();
        attrs.insert("dim".to_string(), Value::Int(dim));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::IllegalDimensionInShape", attrs)
    }

    /// Like `illegal_dimension_in_shape`, but for a dimension that does not fit
    /// in `i64` (`my @a[99999999999999999999]`, or `-9223372036854775808` which
    /// parses as a BigInt): keep the exact value in the message.
    pub fn illegal_dimension_in_shape_bigint(dim: &num_bigint::BigInt) -> Self {
        let msg = format!(
            "Illegal dimension in shape: {}. All dimensions must be integers bigger than 0",
            dim
        );
        let mut attrs = ValueMap::default();
        attrs.insert("dim".to_string(), Value::bigint(dim.clone()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::IllegalDimensionInShape", attrs)
    }

    /// X::Adverb - Unsupported adverb combination on subscript access
    pub fn x_adverb(what: &str, source: &str, nogo: &[String], unexpected: &[String]) -> Self {
        // Rakudo's `X::Adverb.nogo` / `.unexpected` answer the names sorted,
        // and its message is built from those accessors.
        let mut nogo = nogo.to_vec();
        nogo.sort();
        let mut unexpected = unexpected.to_vec();
        unexpected.sort();
        let quoted = |names: &[String]| {
            names
                .iter()
                .map(|s| format!("'{}'", s))
                .collect::<Vec<_>>()
                .join(", ")
        };
        let mut text = match unexpected.len() {
            0 => String::new(),
            1 => format!("Unexpected adverb {}", quoted(&unexpected)),
            n => format!("{n} unexpected adverbs ({})", quoted(&unexpected)),
        };
        if !nogo.is_empty() || text.is_empty() {
            text.push_str(if text.is_empty() { "U" } else { " and u" });
            text.push_str(&format!(
                "nsupported combination of adverbs ({})",
                quoted(&nogo)
            ));
        }
        let msg = crate::word_wrap::naive_word_wrap(
            &format!("{text} passed to {what} on '{source}'."),
            72,
        );
        let mut attrs = ValueMap::default();
        attrs.insert("what".to_string(), Value::str(what.to_string()));
        attrs.insert("source".to_string(), Value::str(source.to_string()));
        attrs.insert(
            "nogo".to_string(),
            Value::array(nogo.iter().map(|s| Value::str(s.to_string())).collect()),
        );
        // `.unexpected` is a list of the unknown adverb names (Raku returns a
        // Seq), so smartmatch against `<foo>` / a regex over its elements works.
        attrs.insert(
            "unexpected".to_string(),
            Value::array(
                unexpected
                    .iter()
                    .map(|s| Value::str(s.to_string()))
                    .collect(),
            ),
        );
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::Adverb", attrs)
    }

    /// X::TypeCheck::Binding::Parameter - Type check failed in binding to parameter
    pub fn typecheck_binding_parameter(
        param: &str,
        expected: &str,
        got: &str,
        message: Option<String>,
    ) -> Self {
        let msg = message.unwrap_or_else(|| {
            format!(
                "X::TypeCheck::Binding::Parameter: Type check failed in binding to parameter '{}'; expected {}, got {}",
                param, expected, got
            )
        });
        let mut attrs = ValueMap::default();
        attrs.insert("parameter".to_string(), Value::str(param.to_string()));
        // raku exposes `.expected` as the expected type OBJECT.
        attrs.insert("expected".to_string(), expected_type_object(expected));
        attrs.insert("got".to_string(), Value::str(got.to_string()));
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::TypeCheck::Binding::Parameter", attrs)
    }

    /// Replace this binding error's `.parameter` with the real `Parameter`
    /// object raku exposes there.
    ///
    /// The plain constructors above store the parameter *name*, which is enough
    /// for the message but not for introspection: raku's
    /// `X::TypeCheck::Binding::Parameter.parameter` is a `Parameter`, and code
    /// that recovers from a binding failure asks it things — `Cro::HTTP::Router`
    /// answers 400 vs 401 vs 404 from `$param.named` and `$param.type`, and
    /// matches the parameter against the mixin type its `is auth` trait
    /// composed, which only a materialized `Parameter` carries.
    pub fn with_parameter_object(
        self,
        pd: &crate::ast::ParamDef,
        interp: Option<&dyn crate::value::signature::SubsetBases>,
    ) -> Self {
        if let Some(ValueView::Instance { attributes, .. }) =
            self.exception.as_deref().map(Value::view)
        {
            attributes.insert(
                "parameter",
                crate::value::signature::make_parameter_value_from_param_def(pd, interp),
            );
        }
        self
    }

    /// Append Rakudo's explanation for a constraint failure of an omitted
    /// optional parameter (`sub f(Int $x? where * > 0) {}; f()`), whose
    /// implicit default -- not a caller's argument -- was what got rejected.
    pub fn with_omitted_optional_note(mut self) -> Self {
        let message = format!("{}\n{OMITTED_OPTIONAL_NOTE}", self.message);
        if let Some(ValueView::Instance { attributes, .. }) =
            self.exception.as_deref().map(Value::view)
        {
            attributes.insert("message", Value::str(message.clone()));
        }
        self.message = message.into();
        self
    }

    /// X::TypeCheck::Binding::Parameter for a callable signature mismatch.
    pub fn typecheck_binding_parameter_signature(param: &str, expected: Value, got: Value) -> Self {
        let text = |signature: &Value| {
            crate::value::signature::extract_sig_info(signature).map_or_else(String::new, |info| {
                crate::value::signature::signature_raku(&info, None)
            })
        };
        let msg = format!(
            "Signature constraint check failed in binding to parameter '{}'; expected {} but got {}",
            param,
            text(&expected),
            text(&got)
        );
        let mut attrs = ValueMap::default();
        attrs.insert("parameter".to_string(), Value::str(param.to_string()));
        attrs.insert("expected".to_string(), expected);
        attrs.insert("got".to_string(), got);
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::TypeCheck::Binding::Parameter", attrs)
    }

    /// Like `typecheck_binding_parameter`, but `.got` carries the actual
    /// offending VALUE (so `got => SomeType` matchers can smartmatch its type)
    /// instead of just the type-name string.
    pub fn typecheck_binding_parameter_value(param: &str, expected: &str, got: Value) -> Self {
        let got_name = crate::value::types::what_type_name(&got);
        let msg = format!(
            "X::TypeCheck::Binding::Parameter: Type check failed in binding to parameter '{}'; expected {}, got {}",
            param, expected, got_name
        );
        let mut attrs = ValueMap::default();
        attrs.insert("parameter".to_string(), Value::str(param.to_string()));
        attrs.insert("expected".to_string(), expected_type_object(expected));
        attrs.insert("got".to_string(), got);
        attrs.insert("message".to_string(), Value::str(msg));
        Self::typed("X::TypeCheck::Binding::Parameter", attrs)
    }
}

/// True when `val` is the type object of the constraint's own nominal type --
/// the shape rakudo appends its "perhaps Nil" hint to. `my Str:D $x = Nil`
/// resets the container to `Str`, so the reported `got` is `Str` and the hint
/// applies; `my Str:D $x = Int` reports `Int` and gets no hint. Only a
/// `:D`-constrained slot can hold such a value, so a constraint without the
/// smiley never matches.
// Cost: O(1).
pub fn is_nominal_type_object_of(constraint: &str, val: &Value) -> bool {
    let ValueView::Package(sym) = val.view() else {
        return false;
    };
    let Some((nominal, smiley)) = constraint.split_once(':') else {
        return false;
    };
    smiley == "D" && sym.as_str() == nominal
}
